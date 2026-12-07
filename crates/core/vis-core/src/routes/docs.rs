pub(super) const ROUTES: super::Area = &[(crate::Method::Get, "/openapi.json", openapi)];

use crate::{ApiError, Gateway, Params, Request, Response, coding, ports::LocalBoxFuture};

// Refer only to the length on WASM. The compiler does not link the asset bytes.
const LEN: usize = include_bytes!("openapi.gen.json.gz").len();
const ETAG: &str = include_str!("openapi-etag.gen.txt");

pub(super) fn openapi<'a>(
    gateway: &'a Gateway,
    request: &'a Request,
    _: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let mut response = if request.headers.get("if-none-match") == Some(ETAG) {
            Response::empty(304)
        } else {
            let gzip = coding::request_accepts_gzip(request);
            let mut answer = Response::bytes(200, "application/json", asset(gateway, gzip).await?);
            if gzip {
                answer.headers.insert("content-encoding", "gzip");
                answer.headers.insert("vary", "Accept-Encoding");
            }
            answer
        };
        response.headers.insert("etag", ETAG);
        response.headers.insert("cache-control", "no-cache");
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

async fn asset(gateway: &Gateway, compressed: bool) -> Result<Vec<u8>, ApiError> {
    if let Some(loader) = &gateway.services().openapi {
        let gzip = loader.load(ETAG, LEN).await?;
        if gzip.len() != LEN {
            return Err(unavailable());
        }
        let identity = coding::inflate(&gzip).map_err(|_| unavailable())?;
        if vis_codec::etag::strong_etag(&identity) != ETAG {
            return Err(unavailable());
        }
        return Ok(if compressed { gzip } else { identity });
    }
    #[cfg(not(target_arch = "wasm32"))]
    return embedded(compressed);
    #[cfg(target_arch = "wasm32")]
    Err(unavailable())
}

#[cfg(not(target_arch = "wasm32"))]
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

#[cfg(all(test, not(target_arch = "wasm32")))]
#[test]
fn native_openapi_matches_the_generated_gzip() {
    let gzip = embedded(true).unwrap();
    assert_eq!(gzip, include_bytes!("openapi.gen.json.gz"));
    assert_eq!(embedded(false).unwrap(), coding::inflate(&gzip).unwrap());
}
