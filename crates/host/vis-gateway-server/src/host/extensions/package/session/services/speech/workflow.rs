//! Run the installed worker speech workflow through fixed local routes.

use super::encode;
use serde_json::{Map, Value, json};
use std::{future::pending, time::Duration};
use tokio::time::{Instant, sleep, timeout, timeout_at};
use vis_codec::base64::{base64_decode, base64_encode};
use vis_gateway_core::{Body, Gateway, Request, Response};
use vis_guest::HostResult;
use vis_guest::native::CallbackCancel;

type Result<T> = std::result::Result<T, Failure>;

struct Failure {
    message: String,
    status: Option<u16>,
    cancelled: bool,
}

impl Failure {
    fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            status: None,
            cancelled: false,
        }
    }

    fn unavailable() -> HostResult {
        HostResult::Error {
            error: "Local speech inference is unavailable.".into(),
            error_data: Some(Map::from_iter([(
                "reason".into(),
                json!("inference-unavailable"),
            )])),
            cancelled: None,
        }
    }

    fn reply(self) -> HostResult {
        HostResult::Error {
            error: self.message,
            error_data: self
                .status
                .map(|code| Map::from_iter([("http-status".into(), json!(code))])),
            cancelled: self.cancelled.then_some(true),
        }
    }
}

struct Route<'a> {
    gateway: &'a Gateway,
    cancel: Option<&'a CallbackCancel>,
    deadline: Instant,
    protocol: String,
}

fn query(path: &str, fields: &[(&str, Option<&Value>)]) -> String {
    let mut path = path.to_owned();
    let mut sep = '?';
    for (key, value) in fields {
        if let Some(value) = value.filter(|value| !value.is_null()) {
            let text = value
                .as_str()
                .map_or_else(|| value.to_string(), str::to_owned);
            path.push(sep);
            path.push_str(key);
            path.push('=');
            path.push_str(&encode(&text));
            sep = '&';
        }
    }
    path
}

fn id(value: Option<&Value>) -> Result<String> {
    value
        .and_then(Value::as_str)
        .filter(|s| !s.trim().is_empty() && !matches!(*s, "." | ".."))
        .map(encode)
        .ok_or_else(|| Failure::new("Give a speech or voice ID."))
}

fn upload(fields: &Map<String, Value>) -> Result<(Vec<u8>, &'static str)> {
    let data = fields
        .get("base64")
        .and_then(Value::as_str)
        .filter(|s| !s.is_empty())
        .ok_or_else(|| Failure::new("Give audio as a base64 string."))?;
    base64_decode(data)
        .map(|bytes| (bytes, "audio/wav"))
        .ok_or_else(|| Failure::new("Give valid Base64 audio."))
}

/// The speech request: the voice, seed and language when set, and the text.
fn speech_body(opts: &Map<String, Value>) -> Value {
    let mut body = fields(
        opts,
        &[
            ("voice", "voice"),
            ("seed", "seed"),
            ("language", "language"),
        ],
    );
    if let Some(body) = body.as_object_mut() {
        body.retain(|_, value| !value.is_null());
        body.insert(
            "text".into(),
            opts.get("text").cloned().unwrap_or(Value::Null),
        );
    }
    body
}

fn json_body(value: &Value) -> Result<(Vec<u8>, &'static str)> {
    serde_json::to_vec(value)
        .map(|bytes| (bytes, "application/json"))
        .map_err(|_| Failure::new("Cannot write the speech request."))
}

fn fields(fields: &Map<String, Value>, keys: &[(&str, &str)]) -> Value {
    Value::Object(
        keys.iter()
            .filter_map(|(source, target)| {
                fields
                    .get(*source)
                    .map(|value| ((*target).to_owned(), value.clone()))
            })
            .collect(),
    )
}

struct Reply {
    status: u16,
    bytes: Vec<u8>,
}

impl Reply {
    fn json(&self) -> Result<Value> {
        let data: Value = serde_json::from_slice(&self.bytes)
            .map_err(|_| Failure::new("The gateway did not return a valid speech reply."))?;
        if !(200..300).contains(&self.status) {
            let mut error = Failure::new(
                data.pointer("/error/message")
                    .and_then(Value::as_str)
                    .map_or_else(
                        || format!("Vis gateway HTTP {}", self.status),
                        str::to_owned,
                    ),
            );
            error.status = Some(self.status);
            return Err(error);
        }
        Ok(data)
    }

    fn audio(self) -> Result<Value> {
        if self.status == 200 {
            return Ok(json!({"base64": base64_encode(&self.bytes)}));
        }
        self.json()?;
        Err(Failure::new("The gateway did not return speech audio."))
    }
}

impl Route<'_> {
    fn request(&self, method: &str, path: &str, body: Option<(Vec<u8>, &'static str)>) -> Request {
        let mut req = Request::new(method, path).owned_stdio();
        req.headers.insert("x-vis-protocol", self.protocol.clone());
        if let Some((bytes, media_type)) = body {
            req.headers.insert("content-type", media_type);
            req = req.with_body(bytes);
        }
        req
    }

    async fn wait<T>(&self, future: impl Future<Output = T>) -> Result<T> {
        let timed = || Failure::new("The speech request timed out.");
        if Instant::now() >= self.deadline {
            return Err(timed());
        }
        tokio::select! {
            biased;
            () = async {
                if let Some(cancel) = self.cancel {
                    crate::host::callbacks::cancelled(cancel).await;
                } else {
                    pending::<()>().await;
                }
            } => {
                let mut failure = Failure::new("The speech request was cancelled.");
                failure.cancelled = true;
                Err(failure)
            }
            result = timeout_at(self.deadline, future) => result.map_err(|_| timed()),
        }
    }

    async fn call(
        &self,
        method: &str,
        path: &str,
        body: Option<(Vec<u8>, &'static str)>,
    ) -> Result<Reply> {
        let req = self.request(method, path, body);
        let Response { status, body, .. } = self.wait(self.gateway.handle(req)).await?;
        let Body::Bytes(bytes) = body else {
            return Err(Failure::new(
                "The gateway did not return a finite speech reply.",
            ));
        };
        Ok(Reply { status, bytes })
    }

    async fn prepare(&self, path: &str) -> Result<()> {
        let mut method = "POST";
        loop {
            let state = self.call(method, path, None).await?.json()?;
            match state.get("status").and_then(Value::as_str) {
                Some("ready") => return Ok(()),
                Some("failed") => {
                    return Err(Failure::new(
                        state
                            .get("error")
                            .and_then(Value::as_str)
                            .unwrap_or("Speech model preparation failed."),
                    ));
                }
                _ => {}
            }
            self.wait(sleep(Duration::from_millis(250))).await?;
            method = "GET";
        }
    }

    async fn poll_job(&self, path: &str, speak: bool) -> Result<Value> {
        loop {
            let job = self.call("GET", path, None).await?.json()?;
            if let Some(error) = job.get("error").and_then(Value::as_str) {
                return Err(Failure::new(error));
            }
            if job.get("is_done").and_then(Value::as_bool) != Some(true) {
                self.wait(sleep(Duration::from_millis(250))).await?;
                continue;
            }
            if !speak {
                return Ok(json!({"text":job.get("text"),"speech_spans":job["speech_spans"]}));
            }
            return self
                .call("GET", &format!("{path}/audio"), None)
                .await?
                .audio();
        }
    }

    async fn job(&self, path: &str, speak: bool) -> Result<Value> {
        let value = self.poll_job(path, speak).await;
        // Delete only the job created here, even if the worker has cancelled.
        let req = self.request("DELETE", path, None);
        let _ = timeout(Duration::from_secs(1), self.gateway.handle(req)).await;
        value
    }

    async fn run(&self, op: &str, opts: &Map<String, Value>) -> Result<Value> {
        let engine = ("engine", opts.get("engine"));
        let voices = "/v1/speech/voices";
        match op {
            "speak" | "transcribe" => self.media(op == "speak", opts).await,
            "voices" => {
                let reply = self
                    .call("GET", &query(voices, &[engine]), None)
                    .await?
                    .json()?;
                Ok(reply.get("voices").cloned().unwrap_or(Value::Null))
            }
            "add-voice" => {
                let path = query(
                    voices,
                    &[
                        engine,
                        ("name", opts.get("name")),
                        ("lang", opts.get("language")),
                        ("text", opts.get("transcript")),
                    ],
                );
                let reply = self
                    .call("POST", &path, Some(upload(opts)?))
                    .await?
                    .json()?;
                Ok(reply.get("voice").cloned().unwrap_or(Value::Null))
            }
            "update-voice" | "remove-voice" => {
                let path = query(
                    &format!("{voices}/{}", id(opts.get("voice_id"))?),
                    &[engine],
                );
                self.change_voice(op == "remove-voice", &path, opts).await
            }
            _ => Err(Failure::new("Unknown speech operation.")),
        }
    }

    /// Speak text or transcribe audio: prepare the model, then wait for the job.
    async fn media(&self, speak: bool, opts: &Map<String, Value>) -> Result<Value> {
        let engine = ("engine", opts.get("engine"));
        let base = if speak { "/v1/speech" } else { "/v1/voice" };
        let body = if speak {
            json_body(&speech_body(opts))?
        } else {
            upload(opts)?
        };
        self.prepare(&query(
            &format!("{base}/model"),
            &[engine, ("voice_id", opts.get("voice"))],
        ))
        .await?;
        let reply = self
            .call(
                "POST",
                &query(
                    base,
                    &[
                        engine,
                        (
                            "preserve_audio",
                            opts.get("preserve_audio").filter(|_| !speak),
                        ),
                    ],
                ),
                Some(body),
            )
            .await?;
        if speak && reply.status == 200 {
            return reply.audio();
        }
        let job = id(reply.json()?.get("id"))?;
        self.job(&format!("{base}/jobs/{job}"), speak).await
    }

    async fn change_voice(
        &self,
        remove: bool,
        path: &str,
        opts: &Map<String, Value>,
    ) -> Result<Value> {
        if remove {
            let reply = self.call("DELETE", path, None).await?;
            return Ok(Value::Bool(
                reply.status != 404
                    && reply.json()?.get("is_forgotten").and_then(Value::as_bool) == Some(true),
            ));
        }
        let changes = fields(
            opts,
            &[
                ("name", "name"),
                ("language", "language"),
                ("transcript", "text"),
            ],
        );
        let reply = self
            .call("PATCH", path, Some(json_body(&changes)?))
            .await?
            .json()?;
        Ok(reply.get("voice").cloned().unwrap_or(Value::Null))
    }
}

pub(in super::super) async fn call(
    gateway: &Gateway,
    payload: &Value,
    cancel: Option<&CallbackCancel>,
) -> HostResult {
    if gateway.services().inference.is_none() {
        return Failure::unavailable();
    }
    let result = async {
        let [op, opts] = payload.as_array().map(Vec::as_slice).unwrap_or_default() else {
            return Err(Failure::new("Give speech options as a map."));
        };
        let opts = opts
            .as_object()
            .ok_or_else(|| Failure::new("Give speech options as a map."))?;
        let op = op
            .as_str()
            .ok_or_else(|| Failure::new("Unknown speech operation."))?;
        let seconds = opts
            .get("timeout")
            .filter(|value| !value.is_null())
            .map_or(Some(600.0), Value::as_f64)
            .filter(|n| n.is_finite() && *n >= 0.0)
            .ok_or_else(|| Failure::new("Give a finite, nonnegative shell wait in seconds."))?;
        let elapsed =
            Duration::try_from_secs_f64(seconds.mul_add(1000.0, 0.0).ceil().mul_add(0.001, 0.0))
                .map_err(|_| Failure::new("Give a finite, nonnegative shell wait in seconds."))?;
        let deadline = Instant::now()
            .checked_add(elapsed)
            .ok_or_else(|| Failure::new("Give a finite, nonnegative shell wait in seconds."))?;
        let mut protocol = gateway.protocol();
        let protocol = protocol
            .as_object_mut()
            .and_then(|row| row.remove("protocol"))
            .ok_or_else(|| Failure::new("Cannot read the gateway protocol."))?
            .to_string();
        Route {
            gateway,
            cancel,
            deadline,
            protocol,
        }
        .run(op, opts)
        .await
    }
    .await;
    result.map_or_else(Failure::reply, |value| HostResult::Value { value })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{cell::RefCell, rc::Rc};
    use vis_gateway_core::{
        Config, Ports,
        ports::{
            Audio, Direction, Inference, Readiness, SpeechBatch, SpeechCatalog, SpeechEngine,
            SpeechModel, SpeechWork,
        },
        services::{ApiFuture, Services},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    use vis_testkit::assert_schema;

    const JOB: &str = "00000000-0000-4000-8000-000000000033";

    #[derive(Default)]
    struct Speech {
        calls: RefCell<Vec<&'static str>>,
    }

    impl Inference for Speech {
        fn speech_catalog(&self, _: Direction) -> ApiFuture<'_, SpeechCatalog> {
            Box::pin(async {
                Ok(SpeechCatalog {
                    selected: Some("fixture".into()),
                    engines: vec![SpeechEngine {
                        id: "fixture".into(),
                        label: "Fixture".into(),
                        voice_import: false,
                    }],
                })
            })
        }
        fn speech_readiness(&self, _: SpeechModel) -> ApiFuture<'_, Value> {
            Box::pin(async { Ok(json!({"status":"ready"})) })
        }
        fn prepare(&self, _: SpeechModel) -> ApiFuture<'_, Value> {
            Box::pin(async {
                self.calls.borrow_mut().push("prepare");
                Ok(json!({"status":"ready"}))
            })
        }
        fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
            Box::pin(async move {
                assert_eq!((work.text.as_str(), work.seed), ("hello", Some(7)));
                self.calls.borrow_mut().push("speak");
                Ok(Audio {
                    bytes: b"fixture wav".to_vec(),
                    media_type: None,
                })
            })
        }
        fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, Value> {
            Box::pin(async move {
                assert!(matches!(
                    work,
                    SpeechBatch::Transcribe {
                        preserve_audio: true,
                        ..
                    }
                ));
                self.calls.borrow_mut().push("submit");
                Ok(json!({"id":JOB}))
            })
        }
        fn speech_job(&self, id: String) -> ApiFuture<'_, Option<Value>> {
            Box::pin(async move {
                assert_eq!(id, JOB);
                self.calls.borrow_mut().push("read");
                Ok(Some(
                    json!({"id":JOB,"direction":"transcribe","is_done":true,"text":"hello","speech_spans":[{"start_ms":100,"end_ms":800}]}),
                ))
            })
        }
        fn forget_speech_job(&self, id: String) -> ApiFuture<'_, ()> {
            Box::pin(async move {
                assert_eq!(id, JOB);
                self.calls.borrow_mut().push("delete");
                Ok(())
            })
        }
    }

    fn gateway(inference: Option<Rc<dyn Inference>>) -> Gateway {
        Gateway::with_services(
            Config {
                force_token: true,
                ..Config::default()
            },
            Ports {
                clock: Rc::new(ManualClock::new(1)),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                inference,
                ..Services::default()
            },
        )
    }

    #[test]
    fn speech_body_keeps_the_spoken_language() {
        let mut opts = Map::new();
        opts.insert("text".into(), json!("Cześć"));
        opts.insert("voice".into(), json!("M1"));
        opts.insert("language".into(), json!("pl"));
        assert_eq!(
            speech_body(&opts),
            json!({"voice":"M1","language":"pl","text":"Cześć"})
        );
        opts.insert("language".into(), Value::Null);
        assert_eq!(speech_body(&opts), json!({"voice":"M1","text":"Cześć"}));
        assert_schema(
            "extension-host",
            "speech_service",
            &json!({"payload":["speak",opts],"result":{"base64":"UklGRg=="}}),
        );
    }

    #[tokio::test]
    async fn speech_workflow_returns_a_typed_absence_without_inference() {
        let HostResult::Error {
            error,
            error_data,
            cancelled,
        } = call(&gateway(None), &json!(["voices", {}]), None).await
        else {
            panic!("expected a refusal")
        };
        assert_eq!(error, "Local speech inference is unavailable.");
        assert_eq!(
            error_data.unwrap().get("reason"),
            Some(&json!("inference-unavailable"))
        );
        assert_eq!(cancelled, None);
    }

    #[tokio::test]
    async fn speech_workflow_prepares_reads_and_deletes_its_job() {
        let port = Rc::new(Speech::default());
        let gw = gateway(Some(port.clone()));
        let wav = base64_encode(b"RIFF1234WAVE................................");
        for (payload, expected) in [
            (
                json!(["speak", {"text":"hello","seed":7}]),
                json!({"base64":base64_encode(b"fixture wav")}),
            ),
            (
                json!(["transcribe", {"base64":wav,"preserve_audio":true}]),
                json!({"text":"hello","speech_spans":[{"start_ms":100,"end_ms":800}]}),
            ),
        ] {
            let result = call(&gw, &payload, None).await;
            let HostResult::Value { value } = result else {
                panic!("expected speech value: {result:?}")
            };
            assert_eq!(value, expected);
            assert_schema(
                "extension-host",
                "speech_service",
                &json!({"payload":payload,"result":value}),
            );
        }
        assert_eq!(
            *port.calls.borrow(),
            [
                "prepare", "speak", "prepare", "submit", "read", "read", "delete"
            ]
        );
    }
}
