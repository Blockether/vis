//! Request and response gzip. Limits apply to the decoded bytes.

use crate::{ApiError, Body, Header, Request, Response};
use crc32fast::hash as crc32;
use miniz_oxide::{
    DataFormat, MZError, MZFlush, MZStatus,
    deflate::compress_to_vec,
    inflate::stream::{InflateState, inflate as inflate_chunk},
};

pub(crate) const INFLATE_LIMIT: usize = 67_108_864;
pub(crate) const MIN_COMPRESS: usize = 1024;
const MEDIA: &[&str] = &[
    "application/json",
    "application/manifest+json",
    "application/vnd.vis.app+json",
    "application/vnd.vis.live+json",
    "application/vnd.vis.live+ndjson",
    "application/wasm",
    "application/x-ndjson",
    "application/xhtml+xml",
    "application/xml",
    "image/svg+xml",
    "text/css",
    "text/csv",
    "text/html",
    "text/javascript",
    "text/markdown",
    "text/plain",
    "text/tab-separated-values",
    "text/xml",
];

fn invalid() -> ApiError {
    ApiError::new(
        400,
        "invalid-request",
        "The request body is not valid gzip.",
    )
    .closing()
}
fn truncated() -> ApiError {
    ApiError::new(
        400,
        "invalid-request",
        "The gzip request body is not complete.",
    )
    .closing()
}

fn header(input: &[u8]) -> Result<usize, ApiError> {
    match input.get(..2) {
        None => return Err(truncated()),
        Some(magic) if magic != [31, 139] => return Err(invalid()),
        Some(_) => (),
    }
    let Some(&[_, _, method, flags, ..]) = input.get(..10) else {
        return Err(truncated());
    };
    if method != 8 || flags & 0xe0 != 0 {
        return Err(invalid());
    }
    let mut pos = 10;
    if flags & 4 != 0 {
        let length = input
            .get(pos..pos + 2)
            .and_then(|b| <[u8; 2]>::try_from(b).ok())
            .ok_or_else(truncated)?;
        pos += 2 + usize::from(u16::from_le_bytes(length));
    }
    for flag in [8, 16] {
        if flags & flag != 0 {
            let end = input
                .get(pos..)
                .and_then(|b| b.iter().position(|&b| b == 0))
                .ok_or_else(truncated)?;
            pos += end + 1;
        }
    }
    if flags & 2 != 0 {
        let sum = input
            .get(pos..pos + 2)
            .and_then(|b| <[u8; 2]>::try_from(b).ok())
            .ok_or_else(truncated)?;
        let covered = input.get(..pos).ok_or_else(truncated)?;
        if crc32(covered) as u16 != u16::from_le_bytes(sum) {
            return Err(invalid());
        }
        pos += 2;
    }
    Ok(pos)
}

/// Inflate at most `limit` bytes.
pub(crate) fn inflate(mut input: &[u8], limit: usize) -> Result<Vec<u8>, ApiError> {
    let mut output = Vec::new();
    while !input.is_empty() {
        input = input.get(header(input)?..).ok_or_else(truncated)?;
        let mut state = InflateState::new_boxed(DataFormat::Raw);
        let mut chunk = [0; 8192];
        let start = output.len();
        loop {
            let result = inflate_chunk(&mut state, input, &mut chunk, MZFlush::None);
            input = input.get(result.bytes_consumed..).ok_or_else(invalid)?;
            if output.len() + result.bytes_written > limit {
                return Err(ApiError::new(413, "payload-too-large", format!("The gzip request body inflates above {limit} bytes. Send it without Content-Encoding.")).closing());
            }
            output.extend_from_slice(chunk.get(..result.bytes_written).ok_or_else(invalid)?);
            match result.status {
                Ok(MZStatus::StreamEnd) => break,
                Ok(_) if result.bytes_written != 0 || result.bytes_consumed != 0 => (),
                Ok(_) | Err(MZError::Buf) => return Err(truncated()),
                Err(_) => return Err(invalid()),
            }
        }
        let Some((&[c0, c1, c2, c3, l0, l1, l2, l3], rest)) = input.split_first_chunk::<8>() else {
            return Err(truncated());
        };
        let plain = output.get(start..).unwrap_or_default();
        if [c0, c1, c2, c3] != crc32(plain).to_le_bytes()
            || [l0, l1, l2, l3] != (plain.len() as u32).to_le_bytes()
        {
            return Err(invalid());
        }
        input = rest;
        // Match GZIPInputStream: after a complete member, skip unrelated trailing bytes.
        if !input.starts_with(&[31, 139]) {
            break;
        }
    }
    Ok(output)
}

/// Level 5 takes a third more time and saves 3 % of the bytes. Level 2 costs 7 % more bytes.
const LEVEL: u8 = 3;

pub(crate) fn gzip(bytes: &[u8]) -> Vec<u8> {
    let mut result = vec![31, 139, 8, 0, 0, 0, 0, 0, 0, 255];
    result.extend(compress_to_vec(bytes, LEVEL));
    result.extend(crc32(bytes).to_le_bytes());
    result.extend((bytes.len() as u32).to_le_bytes());
    result
}

fn accepts_gzip(value: &str) -> bool {
    let mut wildcard = false;
    for entry in value.split(',') {
        let mut parts = entry.trim().split(';');
        let name = parts.next().unwrap_or_default().trim();
        let enabled = parts
            .find_map(|param| {
                let (key, val) = param.split_once('=')?;
                key.trim()
                    .eq_ignore_ascii_case("q")
                    .then(|| val.trim().parse::<f32>().is_ok_and(|q| q > 0.0 && q <= 1.0))
            })
            .unwrap_or(true);
        if name.eq_ignore_ascii_case("gzip") {
            return enabled;
        }
        if name == "*" {
            wildcard = enabled;
        }
    }
    wildcard
}

pub(crate) fn request_accepts_gzip(request: &Request) -> bool {
    request.headers.get(Header::Range).is_none()
        && request
            .headers
            .get(Header::AcceptEncoding)
            .is_some_and(accepts_gzip)
}

pub(crate) fn compressed_media_type(media: &str) -> bool {
    let kind = media.split(';').next().unwrap_or_default().trim();
    MEDIA.iter().any(|known| known.eq_ignore_ascii_case(kind))
}

/// Compress a text answer for a client that takes gzip.
pub fn compress(request: &Request, response: &mut Response) {
    if request.headers.get(Header::Range).is_some()
        || response.headers.get(Header::ContentRange).is_some()
        || response.status == 206
        || response.headers.get(Header::ContentEncoding).is_some()
        || crate::Method::parse(&request.method).is_none()
    {
        return;
    }
    let Some(media) = response.headers.get(Header::ContentType) else {
        return;
    };
    if !compressed_media_type(media) {
        return;
    }
    let Body::Bytes(bytes) = &mut response.body else {
        return;
    };
    if bytes.len() < MIN_COMPRESS {
        return;
    }
    if request_accepts_gzip(request) {
        *bytes = gzip(bytes);
        response.headers.remove(Header::ContentLength);
        response.headers.insert(Header::ContentEncoding, "gzip");
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        Config, Gateway, Ports,
        ports::Readiness,
        testing::{CountedIds, InlineSpawner, ManualClock, ready},
    };
    use std::sync::Arc;

    fn gateway() -> Gateway {
        Gateway::new(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
        )
    }

    fn register(gateway: &Gateway, encoding: &'static str, data: Vec<u8>) -> Response {
        let mut request = Request::new("POST", "/v1/clients").with_body(data);
        request.headers.insert(Header::ContentEncoding, encoding);
        request
            .headers
            .insert(Header::ContentType, "application/x-www-form-urlencoded");
        request
            .headers
            .insert(Header::Protocol, crate::contract_data::PROTOCOL.to_string());
        ready(gateway.handle(request))
    }

    #[test]
    fn gzip_and_curl_json_are_read() {
        let gateway = gateway();
        let input = br#"{"kind":"tui-client","pid":10}"#;
        let first = register(&gateway, " GZIP ", gzip(input));
        assert_eq!(first.status, 200);
        assert_eq!(first.headers.get(Header::AcceptEncoding), Some("gzip"));
        let next = register(&gateway, "identity", input.to_vec());
        let Body::Bytes(bytes) = next.body else {
            unreachable!()
        };
        let data = vis_codec::wire::parse_json(std::str::from_utf8(&bytes).unwrap()).unwrap();
        assert_eq!(data["status"]["client_replacements_total"], 1);
        let concatenated = [gzip(b"hello").as_slice(), &gzip(b" world")].concat();
        assert_eq!(
            inflate(&concatenated, INFLATE_LIMIT).unwrap(),
            b"hello world"
        );
        // Independent gzip stream, with a filename and a stored DEFLATE block.
        const EXTERNAL: &[u8] = &[
            31, 139, 8, 8, 0, 0, 0, 0, 0, 255, 120, 0, 1, 3, 0, 252, 255, 97, 98, 99, 194, 65, 36,
            53, 3, 0, 0, 0,
        ];
        assert_eq!(inflate(EXTERNAL, INFLATE_LIMIT).unwrap(), b"abc");
    }

    #[test]
    fn gzip_refusal_advertises_gzip_and_closes_the_socket() {
        let gateway = gateway();
        let mut bad_crc = gzip(b"{}");
        let crc = bad_crc.len() - 8;
        bad_crc[crc] ^= 1;
        let good = gzip(b"{}");
        for (encoding, bytes, status, code) in [
            (
                "gzip",
                br#"{"plain": true}"#.to_vec(),
                400,
                "invalid-request",
            ),
            (
                "gzip",
                good[..good.len() / 2].to_vec(),
                400,
                "invalid-request",
            ),
            ("gzip", bad_crc, 400, "invalid-request"),
            ("br", vec![], 415, "unsupported-content-encoding"),
            ("gzip, gzip", vec![], 415, "unsupported-content-encoding"),
        ] {
            let response = register(&gateway, encoding, bytes);
            assert_eq!(response.status, status);
            assert_eq!(response.headers.get(Header::Connection), Some("close"));
            assert_eq!(response.headers.get(Header::AcceptEncoding), Some("gzip"));
            let Body::Bytes(bytes) = response.body else {
                unreachable!()
            };
            assert_eq!(
                vis_codec::wire::parse_json(std::str::from_utf8(&bytes).unwrap()).unwrap()["error"]
                    ["type"],
                code
            );
        }
        assert_eq!(register(&gateway, "gzip", vec![]).status, 200);
    }

    #[test]
    fn gzip_inflate_checks_the_decoded_size() {
        let mut large = vec![b' '; INFLATE_LIMIT + 1];
        large[0] = b'{';
        large[1] = b'}';
        let at_limit = gzip(&large[..INFLATE_LIMIT]);
        let above = gzip(&large);
        drop(large);
        assert_eq!(
            inflate(&at_limit, INFLATE_LIMIT).unwrap().len(),
            INFLATE_LIMIT
        );
        assert_eq!(inflate(&above, INFLATE_LIMIT).unwrap_err().status, 413);
    }

    #[test]
    fn only_large_allowed_types_are_compressed() {
        for method in ["GET", "POST", "PUT", "PATCH", "DELETE"] {
            for (status, media, size, coding, expected) in [
                (200, "application/json", 1024, "gzip", true),
                (200, "application/json", 1023, "gzip", false),
                (200, "application/json", 1024, "gzip;q=0,*;q=1", false),
                (
                    200,
                    "text/plain; version=0.0.4",
                    4000,
                    "br, GZIP;q=0.3",
                    true,
                ),
                (200, "application/vnd.vis.live+ndjson", 4000, "gzip", true),
                (206, "text/plain", 4000, "gzip", false),
                (200, "audio/wav", 4000, "gzip", false),
                (200, "application/octet-stream", 4000, "gzip", false),
                (200, "text/event-stream", 4000, "gzip", false),
            ] {
                let mut request = Request::new(method, "/type");
                request.headers.insert(Header::AcceptEncoding, coding);
                let original = vec![b'x'; size];
                let mut response = Response::bytes(status, media, original.clone());
                compress(&request, &mut response);
                assert_eq!(
                    response.headers.get(Header::ContentEncoding),
                    expected.then_some("gzip")
                );
                if expected {
                    let Body::Bytes(bytes) = response.body else {
                        unreachable!()
                    };
                    assert_eq!(inflate(&bytes, INFLATE_LIMIT).unwrap(), original);
                }
            }
        }
    }
}
