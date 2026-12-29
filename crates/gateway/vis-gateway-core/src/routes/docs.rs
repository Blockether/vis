pub(super) const ROUTES: super::Area = &[(crate::Method::Get, "/openapi.json", openapi)];

use crate::{ApiError, Gateway, Header, Params, Request, Response, coding, ports::BoxFuture};

const ETAG: &str = include_str!("openapi-etag.gen.txt");

pub(super) fn openapi<'a>(
    _: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let mut response = if request.headers.get(Header::IfNoneMatch) == Some(ETAG) {
            Response::empty(304)
        } else {
            let gzip = coding::request_accepts_gzip(request);
            let mut answer = Response::bytes(200, "application/json", embedded(gzip)?);
            if gzip {
                answer.headers.insert(Header::ContentEncoding, "gzip");
                answer.headers.insert(Header::Vary, "Accept-Encoding");
            }
            answer
        };
        response.headers.insert(Header::Etag, ETAG);
        response.headers.insert(Header::CacheControl, "no-cache");
        Ok(response)
    })
}

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "openapi-unavailable",
        "The OpenAPI asset is not available.",
    )
}

fn embedded(compressed: bool) -> Result<Vec<u8>, ApiError> {
    use std::sync::OnceLock;
    static IDENTITY: OnceLock<Option<Vec<u8>>> = OnceLock::new();
    static GZIP: OnceLock<Vec<u8>> = OnceLock::new();
    let body = IDENTITY
        .get_or_init(|| {
            let bytes = vis_codec::compression::decompress(
                include_bytes!("openapi.gen.json.zst"),
                2 * 1024 * 1024,
            )
            .ok()?;
            (vis_codec::etag::strong_etag(&bytes) == ETAG).then_some(bytes)
        })
        .as_ref()
        .ok_or_else(unavailable)?;
    if compressed {
        Ok(GZIP.get_or_init(|| coding::gzip(body)).clone())
    } else {
        Ok(body.clone())
    }
}

#[cfg(test)]
#[test]
fn gzip_openapi_inflates_to_the_embedded_document() {
    let gzip = embedded(true).unwrap();
    assert_eq!(
        embedded(false).unwrap(),
        coding::inflate(&gzip, coding::INFLATE_LIMIT).unwrap()
    );
}
