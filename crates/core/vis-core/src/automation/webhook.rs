//! Verify a delivery before it can consume a rate limit or start a run.
use crate::http::Headers;
use serde_json::Value;
use vis_codec::{
    etag::hmac_sha256,
    storage::{base64_decode, base64_encode},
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
    kind: &str,
    secret: &str,
    headers: &Headers,
    body: &[u8],
    now: i64,
) -> Result<(), &'static str> {
    let get = |name| headers.get(name).ok_or(BAD);
    let fresh = |s: &str| {
        s.trim()
            .parse::<i64>()
            .ok()
            .is_some_and(|s| (now / 1000).abs_diff(s) <= 300)
    };
    let valid = match kind {
        "github" => confirmed(
            hmac_sha256(secret.as_bytes(), &[body]),
            get("x-hub-signature-256")?
                .strip_prefix("sha256=")
                .and_then(hex),
        ),
        "generic" => {
            let time = get("x-webhook-timestamp")?.trim();
            let sig = get("x-webhook-signature-v2")?.trim();
            if !fresh(time) {
                return Err(OLD);
            }
            confirmed(
                hmac_sha256(secret.as_bytes(), &[time.as_bytes(), b".", body]),
                hex(sig),
            )
        }
        "standard" => {
            let id = get("webhook-id")?;
            let time = get("webhook-timestamp")?;
            let sig = get("webhook-signature")?;
            if !fresh(time) {
                return Err(OLD);
            }
            let expected = standard_mac(secret, id, time, body).ok_or(BAD)?;
            sig.split_whitespace()
                .map(|s| confirmed(expected, s.strip_prefix("v1,").and_then(base64_decode)))
                .fold(false, |a, b| a | b)
        }
        "token" => {
            let token = headers
                .get("x-gitlab-token")
                .or_else(|| headers.get("x-webhook-token"))
                .or_else(|| {
                    headers.get("authorization").map(|a| {
                        a.get(..7)
                            .filter(|s| s.eq_ignore_ascii_case("bearer "))
                            .and_then(|_| a.get(7..))
                            .unwrap_or(a)
                    })
                });
            token.is_some_and(|s| crate::secret_eq(secret, s.trim()))
        }
        _ => false,
    };
    valid.then_some(()).ok_or(BAD)
}

pub fn delivery_id(headers: &Headers) -> Option<&str> {
    [
        "x-github-delivery",
        "webhook-id",
        "x-gitlab-event-uuid",
        "idempotency-key",
        "x-request-id",
    ]
    .into_iter()
    .filter_map(|name| headers.get(name).map(str::trim))
    .find(|x| !x.is_empty())
}

pub fn event_passes(trigger: &Value, headers: &Headers, payload: &Value) -> bool {
    let Some(events) = trigger["events"].as_array().filter(|a| !a.is_empty()) else {
        return true;
    };
    let event = ["x-github-event", "x-gitlab-event", "x-webhook-event"]
        .into_iter()
        .find_map(|k| headers.get(k))
        .or_else(|| {
            ["type", "event_type", "object_kind"]
                .into_iter()
                .find_map(|k| payload[k].as_str())
        });
    event.is_some_and(|event| {
        events.iter().any(|e| {
            e == event
                || payload["action"]
                    .as_str()
                    .is_some_and(|s| e == &format!("{event}.{s}"))
        })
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

pub fn filters_pass(trigger: &Value, payload: &Value) -> bool {
    trigger["filters"]
        .as_array()
        .into_iter()
        .flatten()
        .all(|filter| {
            let Some(value) = filter["field"]
                .as_str()
                .and_then(|path| value_at(payload, path))
            else {
                return false;
            };
            if let Some(e) = filter.get("equals") {
                e == value
            } else if let Some(s) = filter["contains"].as_str() {
                value.as_str().is_some_and(|v| v.contains(s))
                    || value.as_array().is_some_and(|xs| xs.iter().any(|v| v == s))
            } else {
                filter["in"].as_array().is_some_and(|xs| xs.contains(value))
            }
        })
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
        h.insert("webhook-id", "test-id");
        h.insert("webhook-timestamp", "50");
        h.insert("webhook-signature", format!("v1,invalid {sig}"));
        for (body, time, expected) in [
            (r#"{"a":1}"#, 50_000, Ok(())),
            (r#"{"a": 1}"#, 50_000, Err(BAD)),
            (r#"{"a":1}"#, 351_000, Err(OLD)),
        ] {
            assert_eq!(
                verify("standard", "secret", &h, body.as_bytes(), time),
                expected,
                "{time} {body}"
            );
        }
    }

    #[test]
    fn tests_action_and_array_path_without_evaluating_text() {
        let payload = json!({"type":"pull_request","action":"opened","values":["text"]});
        let trigger = json!({"events":["pull_request.opened"],"filters":[{"field":"values.0","equals":"text"}]});
        assert!(event_passes(&trigger, &Headers::default(), &payload));
        assert!(filters_pass(&trigger, &payload));
        assert_eq!(
            render("{values.0}/{unknown}/{__raw__}", &payload, "raw"),
            "text/{unknown}/raw"
        );
    }
}
