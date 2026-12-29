use crate::{ApiError, Gateway, QueryKey, Request, Response, secret_eq};
use vis_codec::etag::hmac_sha256;
use vis_contract::{
    base64::base64_encode,
    routes::{Param, match_path},
    turns::AttachmentLink,
};

pub(super) const FILE: &str = "/v1/sessions/:sid/fs/file/content";
pub(super) const ITERATION: &str = "/v1/sessions/:sid/iterations/:iid/attachments/:idx";
pub(super) const TURN: &str = "/v1/sessions/:sid/turns/:tid/attachments/:aid";
pub(super) const TTL: u64 = 12 * 60 * 60 * 1000;

pub(crate) fn presented(request: &Request) -> bool {
    request.method == "GET"
        && request
            .query_raw(QueryKey::Ticket)
            .is_some_and(|s| !s.trim().is_empty())
        && (match_path(FILE, &request.path).is_some()
            || match_path(TURN, &request.path).is_some()
            || match_path(ITERATION, &request.path).is_some_and(|p| {
                p.get(Param::Idx)
                    .is_some_and(|s| s.bytes().all(|b| b.is_ascii_digit()))
            }))
}

pub(super) fn signature(g: &Gateway, fields: &[&str]) -> Option<String> {
    // Do not let a path component move data into another signed field.
    let (_, prefix) = fields.split_last()?;
    if prefix.iter().any(|field| field.contains(['\n', '\r'])) {
        return None;
    }
    let mac = hmac_sha256(&g.ticket_key.0?, &[fields.join("\n").as_bytes()]);
    Some(
        base64_encode(&mac)
            .trim_end_matches('=')
            .replace('+', "-")
            .replace('/', "_"),
    )
}

pub(crate) struct Key(Option<[u8; 32]>);

impl std::fmt::Debug for Key {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Key(..)")
    }
}

pub(crate) fn key(token: &str, random: &dyn crate::ports::Random) -> Key {
    Key(if token.trim().is_empty() {
        let mut bytes = [0; 32];
        random.fill(&mut bytes).then_some(bytes)
    } else {
        Some(hmac_sha256(
            token.as_bytes(),
            &[b"vis fs content ticket v1"],
        ))
    })
}

pub(super) fn invalid() -> ApiError {
    ApiError::new(401, "invalid-ticket", "missing or invalid content ticket")
}

pub(super) fn check(
    g: &Gateway,
    req: &Request,
    expected: impl FnOnce(&str) -> Option<String>,
    remedy: &str,
) -> Result<(), ApiError> {
    let expires = req
        .query_raw(QueryKey::Expires)
        .filter(|s| !s.is_empty() && s.len() <= 15 && s.bytes().all(|b| b.is_ascii_digit()))
        .and_then(|s| s.parse::<u64>().ok())
        .ok_or_else(invalid)?;
    let supplied = req.query_raw(QueryKey::Ticket).ok_or_else(invalid)?;
    if !expected(&expires.to_string()).is_some_and(|mac| secret_eq(&mac, &supplied)) {
        return Err(invalid());
    }
    if expires < g.ports().clock.wall_ms() {
        return Err(ApiError::new(
            401,
            "ticket-expired",
            format!("the content ticket expired; {remedy}"),
        ));
    }
    Ok(())
}

pub(super) fn attachment_check(
    g: &Gateway,
    req: &Request,
    fields: [&str; 4],
) -> Result<(), ApiError> {
    check(
        g,
        req,
        |expires| signature(g, &[fields[0], fields[1], fields[2], fields[3], expires]),
        "ask the attachment link route again",
    )
}

pub(super) fn attachment_link(
    g: &Gateway,
    path: &str,
    fields: [&str; 4],
) -> Result<Response, ApiError> {
    let expires = g.ports().clock.wall_ms().saturating_add(TTL);
    let mac = signature(
        g,
        &[
            fields[0],
            fields[1],
            fields[2],
            fields[3],
            &expires.to_string(),
        ],
    )
    .ok_or_else(|| {
        ApiError::new(
            503,
            "ticket-unavailable",
            "a content ticket is not available",
        )
    })?;
    super::common::answer(
        200,
        AttachmentLink {
            content_url: format!("{path}?expires={expires}&ticket={mac}"),
            expires_at: expires,
        },
    )
}

pub(super) fn url_encode(value: &str) -> String {
    use std::fmt::Write as _;
    let mut out = String::new();
    for b in value.bytes() {
        if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'.' | b'_' | b'~') {
            out.push(char::from(b));
        } else {
            let _ = write!(out, "%{b:02X}");
        }
    }
    out
}
