//! Run speech SDK operations on the gateway loop.

pub(super) mod workflow;

use serde_json::{Value, json};
use std::fmt::Write;
use vis_codec::base64::base64_encode;
use vis_gateway_core::{Body, Gateway, Request, Response};
use vis_guest::HostResult;

#[derive(Clone, Copy)]
pub(super) enum Door {
    Job,
    Transcription,
    Model,
    Sample,
}

impl Door {
    pub(super) fn named(name: &str) -> Option<Self> {
        Some(match name {
            "speech-events" => Self::Job,
            "speech-transcription-events" => Self::Transcription,
            "speech-model" => Self::Model,
            "voice-sample" => Self::Sample,
            _ => return None,
        })
    }

    fn request(self, payload: &Value) -> Option<Request> {
        let fields = payload.as_object()?;
        let id = |key| {
            let id = fields.get(key)?.as_str()?;
            (!id.trim().is_empty() && !matches!(id, "." | "..")).then(|| encode(id))
        };
        let (prepare, path) = match self {
            Self::Job | Self::Transcription if fields.len() == 1 => {
                let base = if matches!(self, Self::Job) {
                    "speech"
                } else {
                    "voice"
                };
                (false, format!("/v1/{base}/jobs/{}", id("job_id")?))
            }
            Self::Model
                if fields
                    .keys()
                    .all(|key| matches!(key.as_str(), "engine" | "prepare")) =>
            {
                let prepare = match fields.get("prepare") {
                    None => false,
                    Some(value) => value.as_bool()?,
                };
                (prepare, "/v1/speech/model".into())
            }
            Self::Sample
                if fields
                    .keys()
                    .all(|key| matches!(key.as_str(), "engine" | "voice_id")) =>
            {
                (
                    false,
                    format!("/v1/speech/voices/{}/sample", id("voice_id")?),
                )
            }
            _ => return None,
        };
        // Only these fixed routes can use trusted in-process transport.
        let mut req = Request::new(if prepare { "POST" } else { "GET" }, &path).owned_stdio();
        if let Some(engine) = fields.get("engine") {
            req.raw_query = Some(format!("engine={}", encode(engine.as_str()?)));
        }
        Some(req)
    }

    pub(super) async fn call(
        self,
        gateway: &Gateway,
        session: Option<&str>,
        payload: Value,
    ) -> HostResult {
        let Some(mut req) = self.request(&payload) else {
            return error(400, "Give valid speech options.".into());
        };
        if req.method == "POST" && session.is_none() {
            return error(
                403,
                "A change through the host needs a bound Vis session, or a new session with a root"
                    .into(),
            );
        }
        req.headers
            .insert("x-vis-protocol", gateway.protocol()["protocol"].to_string());
        self.result(gateway.handle(req).await)
    }

    fn result(self, reply: Response) -> HostResult {
        let Body::Bytes(bytes) = reply.body else {
            return error(
                502,
                "The gateway did not return a finite speech reply.".into(),
            );
        };
        if matches!(self, Self::Sample) && reply.status == 200 {
            return HostResult::Value {
                value: json!({"base64": base64_encode(&bytes)}),
            };
        }
        let value: Value = match serde_json::from_slice(&bytes) {
            Ok(value) => value,
            Err(_) => {
                return error(
                    502,
                    "The gateway did not return a valid speech reply.".into(),
                );
            }
        };
        if (200..300).contains(&reply.status) {
            HostResult::Value { value }
        } else {
            let message = value["error"]["message"].as_str().map_or_else(
                || format!("Vis gateway HTTP {}", reply.status),
                str::to_owned,
            );
            error(reply.status, message)
        }
    }
}

fn encode(text: &str) -> String {
    let mut out = String::new();
    for byte in text.bytes() {
        if byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'.' | b'_' | b'~') {
            out.push(char::from(byte));
        } else {
            _ = write!(out, "%{byte:02X}");
        }
    }
    out
}

fn error(status: u16, error: String) -> HostResult {
    HostResult::Error {
        error,
        error_data: Some(
            [("http-status".into(), json!(status))]
                .into_iter()
                .collect(),
        ),
        cancelled: None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_testkit::assert_schema;

    #[test]
    fn jobs_and_samples_use_fixed_paths_and_escape_parameters() {
        for (door, base) in [(Door::Job, "speech"), (Door::Transcription, "voice")] {
            let req = door.request(&json!({"job_id":"a/b?c"})).unwrap();
            assert_eq!(req.path, format!("/v1/{base}/jobs/a%2Fb%3Fc"));
            assert!(req.raw_query.is_none());
            assert!(door.request(&json!({"job_id":".."})).is_none());
            assert!(door.request(&json!({"job_id":"x","engine":"y"})).is_none());
        }
        let payload = json!({"voice_id":"voice:1","engine":"a & b"});
        let req = Door::Sample.request(&payload).unwrap();
        assert_eq!(req.path, "/v1/speech/voices/voice%3A1/sample");
        assert_eq!(req.raw_query.as_deref(), Some("engine=a%20%26%20b"));
        let HostResult::Value { value } =
            Door::Sample.result(Response::bytes(200, "audio/wav", vec![1, 2, 3]))
        else {
            panic!("expected sample bytes");
        };
        assert_eq!(value, json!({"base64":"AQID"}));
        assert_schema(
            "extension-host",
            "voice-sample_service",
            &json!({"payload":payload,"result":value}),
        );
    }

    #[test]
    fn inference_routes_keep_the_public_result_without_a_backend() {
        use std::sync::Arc;
        use vis_gateway_core::{
            Config, Ports,
            ports::Readiness,
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        let gateway = Gateway::new(
            Config {
                force_token: true,
                ..Config::default()
            },
            Ports {
                clock: Arc::new(ManualClock::new(1)),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
        );
        let payload = json!({});
        let HostResult::Value { value } = ready(Door::Model.call(&gateway, None, payload.clone()))
        else {
            panic!("expected the model state");
        };
        assert_schema(
            "extension-host",
            "speech-model_service",
            &json!({"payload":payload,"result":value}),
        );
        let HostResult::Error { error_data, .. } =
            ready(Door::Model.call(&gateway, None, json!({"prepare":true})))
        else {
            panic!("expected no permission to prepare the model");
        };
        assert_eq!(error_data.unwrap()["http-status"], 403);
    }

    #[test]
    fn model_selects_prepare_only_for_a_boolean_true() {
        assert_eq!(Door::Model.request(&json!({})).unwrap().method, "GET");
        assert_eq!(
            Door::Model
                .request(&json!({"prepare":true}))
                .unwrap()
                .method,
            "POST"
        );
        assert!(Door::Model.request(&json!({"prepare":"true"})).is_none());
        assert!(
            Door::Model
                .request(&json!({"voice_id":"not-allowed"}))
                .is_none()
        );
        let HostResult::Error {
            error, error_data, ..
        } = Door::Model.result(Response::json(
            501,
            &json!({"error":{"message":"Unavailable"}}),
        ))
        else {
            panic!("expected a refusal");
        };
        assert_eq!(error, "Unavailable");
        assert_eq!(error_data.unwrap()["http-status"], 501);
    }
}
