//! Verify a delivery before it can consume a rate limit or start a run.
use crate::Header;
use crate::http::Headers;
use serde_json::Value;
use vis_codec::etag::hmac_sha256;
use vis_contract::{
    automations::{WebhookFilter, WebhookTriggerSignature},
    base64::{base64_decode, base64_encode},
    nullable::Nullable,
};

fn confirmed(expected: [u8; 32], supplied: Option<Vec<u8>>) -> bool {
    let Some(supplied) = supplied.and_then(|v| <[u8; 32]>::try_from(v).ok()) else {
        return false;
    };
    std::hint::black_box(
        expected
            .into_iter()
            .zip(supplied)
            .fold(0, |diff, (a, b)| diff | (a ^ b)),
    ) == 0
}

fn hex(text: &str) -> Option<Vec<u8>> {
    if text.len() != 64 || !text.is_ascii() {
        return None;
    }
    (0..64)
        .step_by(2)
        .map(|i| {
            text.get(i..i + 2)
                .and_then(|pair| u8::from_str_radix(pair, 16).ok())
        })
        .collect()
}

fn standard_mac(secret: &str, id: &str, timestamp: &str, body: &[u8]) -> Option<[u8; 32]> {
    let key = if let Some(raw) = secret.strip_prefix("whsec_") {
        base64_decode(raw)?
    } else {
        secret.as_bytes().to_vec()
    };
    Some(hmac_sha256(
        &key,
        &[id.as_bytes(), b".", timestamp.as_bytes(), b".", body],
    ))
}

pub fn standard_signature(secret: &str, id: &str, timestamp: &str, body: &[u8]) -> Option<String> {
    Some(format!(
        "v1,{}",
        base64_encode(&standard_mac(secret, id, timestamp, body)?)
    ))
}

const BAD: &str = "The webhook signature is not valid";
const OLD: &str = "The webhook timestamp is outside the allowed window";

pub fn verify(
    kind: WebhookTriggerSignature,
    secret: &str,
    headers: &Headers,
    body: &[u8],
    now: u64,
) -> Result<(), &'static str> {
    let get = |name| headers.get(name).ok_or(BAD);
    let fresh = |s: &str| {
        s.trim()
            .parse::<u64>()
            .ok()
            .is_some_and(|s| (now / 1000).abs_diff(s) <= 300)
    };
    let valid = match kind {
        WebhookTriggerSignature::Github => confirmed(
            hmac_sha256(secret.as_bytes(), &[body]),
            get(Header::HubSignature)?
                .strip_prefix("sha256=")
                .and_then(hex),
        ),
        WebhookTriggerSignature::Generic => {
            let time = get(Header::GenericTimestamp)?.trim();
            let sig = get(Header::GenericSignature)?.trim();
            if !fresh(time) {
                return Err(OLD);
            }
            confirmed(
                hmac_sha256(secret.as_bytes(), &[time.as_bytes(), b".", body]),
                hex(sig),
            )
        }
        WebhookTriggerSignature::Standard => {
            let id = get(Header::WebhookId)?;
            let time = get(Header::WebhookTimestamp)?;
            let sig = get(Header::WebhookSignature)?;
            if !fresh(time) {
                return Err(OLD);
            }
            let expected = standard_mac(secret, id, time, body).ok_or(BAD)?;
            sig.split_whitespace()
                .map(|s| confirmed(expected, s.strip_prefix("v1,").and_then(base64_decode)))
                .fold(false, |a, b| a | b)
        }
        WebhookTriggerSignature::Token => {
            let token = headers
                .get(Header::GitlabToken)
                .or_else(|| headers.get(Header::WebhookToken))
                .or_else(|| {
                    headers.get(Header::Authorization).map(|a| {
                        a.get(..7)
                            .filter(|s| s.eq_ignore_ascii_case("bearer "))
                            .and_then(|_| a.get(7..))
                            .unwrap_or(a)
                    })
                });
            token.is_some_and(|s| crate::secret_eq(secret, s.trim()))
        }
    };
    valid.then_some(()).ok_or(BAD)
}

pub fn delivery_id(headers: &Headers) -> Option<&str> {
    [
        Header::GithubDelivery,
        Header::WebhookId,
        Header::GitlabEventUuid,
        Header::IdempotencyKey,
        Header::XRequestId,
    ]
    .into_iter()
    .filter_map(|name| headers.get(name).map(str::trim))
    .find(|x| !x.is_empty())
}

/// Whether the sender's event is one of `events`. An empty list accepts each event.
pub fn event_passes(events: &[String], headers: &Headers, payload: &Value) -> bool {
    if events.is_empty() {
        return true;
    }
    let text = |key| payload.get(key).and_then(Value::as_str);
    let event = [
        Header::GithubEvent,
        Header::GitlabEvent,
        Header::WebhookEvent,
    ]
    .into_iter()
    .find_map(|name| headers.get(name))
    .or_else(|| {
        ["type", "event_type", "object_kind"]
            .into_iter()
            .find_map(text)
    });
    event.is_some_and(|event| {
        let exact = text("action").map(|action| format!("{event}.{action}"));
        events
            .iter()
            .any(|one| one == event || Some(one) == exact.as_ref())
    })
}

fn value_at<'a>(mut value: &'a Value, path: &str) -> Option<&'a Value> {
    for key in path.split_terminator('.') {
        value = if value.is_array() && key.bytes().all(|b| b.is_ascii_digit()) {
            value.get(key.parse::<usize>().ok()?)?
        } else {
            value.get(key)?
        };
    }
    Some(value)
}

/// Whether the payload passes the test of `filter`.
pub fn filter_passes(filter: &WebhookFilter, payload: &Value) -> bool {
    let Some(value) = value_at(payload, &filter.field) else {
        return false;
    };
    match &filter.equals {
        Nullable::Value(wanted) => return wanted == value,
        Nullable::Null => return value.is_null(),
        Nullable::Absent => {}
    }
    if let Some(part) = &filter.contains {
        return value.as_str().is_some_and(|text| text.contains(part))
            || value
                .as_array()
                .is_some_and(|items| items.iter().any(|item| item == part));
    }
    filter
        .r#in
        .as_ref()
        .is_some_and(|list| list.contains(value))
}

pub fn render(mut template: &str, payload: &Value, raw: &str) -> String {
    let mut out = String::new();
    while let Some((before, tail)) = template.split_once('{') {
        out.push_str(before);
        let name = tail
            .bytes()
            .take_while(|b| b.is_ascii_alphanumeric() || b"_.-".contains(b))
            .count();
        if name > 0
            && !tail.starts_with(['.', '-'])
            && let Some((key, rest)) = tail.split_at_checked(name)
            && let Some(after) = rest.strip_prefix('}')
        {
            let rendered;
            let value = if key == "__raw__" {
                Some(raw)
            } else if let Some(v) = value_at(payload, key) {
                rendered = v.as_str().map_or_else(|| v.to_string(), str::to_owned);
                Some(rendered.as_str())
            } else {
                None
            };
            if let Some(v) = value {
                out.push_str(v.get(..v.floor_char_boundary(4000)).unwrap_or(v));
                if v.len() > 4000 {
                    out.push('…');
                }
            } else {
                out.push('{');
                out.push_str(key);
                out.push('}');
            }
            template = after;
        } else {
            out.push('{');
            template = tail;
        }
    }
    out.push_str(template);
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn signs_raw_bytes_checks_time_and_accepts_a_rotation_list() {
        let mut h = Headers::default();
        let sig = standard_signature("secret", "test-id", "50", b"{\"a\":1}").unwrap();
        h.insert(Header::WebhookId, "test-id");
        h.insert(Header::WebhookTimestamp, "50");
        h.insert(Header::WebhookSignature, format!("v1,invalid {sig}"));
        for (body, time, expected) in [
            (r#"{"a":1}"#, 50_000, Ok(())),
            (r#"{"a": 1}"#, 50_000, Err(BAD)),
            (r#"{"a":1}"#, 351_000, Err(OLD)),
        ] {
            assert_eq!(
                verify(
                    WebhookTriggerSignature::Standard,
                    "secret",
                    &h,
                    body.as_bytes(),
                    time
                ),
                expected,
                "{time} {body}"
            );
        }
    }

    #[test]
    fn tests_action_and_array_path_without_evaluating_text() {
        let payload = json!({"type":"pull_request","action":"opened","values":["text"]});
        let events = ["pull_request.opened".to_owned()];
        assert!(event_passes(&events, &Headers::default(), &payload));
        assert!(!event_passes(
            &["pull_request.closed".to_owned()],
            &Headers::default(),
            &payload
        ));
        let mut filter = WebhookFilter::new("values.0".into());
        assert!(!filter_passes(&filter, &payload));
        filter.contains = Some("ex".into());
        assert!(filter_passes(&filter, &payload));
        filter.equals = Nullable::Value(json!("text"));
        assert!(filter_passes(&filter, &payload));
        filter.equals = Nullable::Null;
        assert!(!filter_passes(&filter, &payload));
        assert_eq!(
            render("{values.0}/{unknown}/{__raw__}", &payload, "raw"),
            "text/{unknown}/raw"
        );
    }
}
