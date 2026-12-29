//! Run the installed worker speech workflow through fixed local routes.

use super::{audio, segment};
use crate::{
    client::{PROTOCOL, escaped, refusal},
    host::extensions::package::gateway_call::shaped,
};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::{Value, json};
use std::{future::pending, time::Duration};
use tokio::time::{Instant, sleep, timeout, timeout_at};
use vis_codec::base64::base64_decode;
use vis_contract::{
    nullable::Nullable,
    open::fields_of,
    voice::{
        Forgotten, ImportedVoice, SpeechJob, SpeechJobSpeechSpans, SpeechModelState,
        SpeechModelStatus, SpeechVoices, VoiceEdit,
    },
};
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
            error_data: Some(fields_of(Unavailable {
                reason: "inference-unavailable",
            })),
            cancelled: None,
        }
    }

    fn reply(self) -> HostResult {
        HostResult::Error {
            error: self.message,
            error_data: self.status.map(|status| fields_of(Refused { status })),
            cancelled: self.cancelled.then_some(true),
        }
    }
}

/// The error data when no speech engine can answer.
#[derive(Serialize)]
struct Unavailable {
    reason: &'static str,
}

/// The error data of a speech route that refused the request.
#[derive(Serialize)]
struct Refused {
    #[serde(rename = "http-status")]
    status: u16,
}

struct Route<'a> {
    gateway: &'a Gateway,
    cancel: Option<&'a CallbackCancel>,
    deadline: Instant,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum Operation {
    Voices,
    Speak,
    Transcribe,
    AddVoice,
    UpdateVoice,
    RemoveVoice,
}

/// The options of `speech_service` in `extension-host.json`. Each operation reads its own.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Options {
    engine: Option<String>,
    timeout: Option<f64>,
    voice: Option<String>,
    language: Nullable<String>,
    /// The speech route checks the text and the seed.
    text: Value,
    seed: Option<Value>,
    base64: Option<String>,
    preserve_audio: Option<bool>,
    voice_id: Option<String>,
    name: Nullable<String>,
    transcript: Nullable<String>,
}

/// The body of `/v1/speech`.
#[derive(Serialize)]
struct SpeechBody<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    voice: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    seed: Option<&'a Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    language: Option<&'a String>,
    text: &'a Value,
}

impl<'a> From<&'a Options> for SpeechBody<'a> {
    fn from(opts: &'a Options) -> Self {
        Self {
            voice: opts.voice.as_deref(),
            seed: opts.seed.as_ref(),
            language: opts.language.value(),
            text: &opts.text,
        }
    }
}

fn query(path: &str, fields: &[(&str, Option<&str>)]) -> String {
    let mut path = path.to_owned();
    let mut sep = '?';
    for (key, value) in fields {
        if let Some(value) = value {
            path.push(sep);
            path.push_str(key);
            path.push('=');
            path.push_str(&escaped(value));
            sep = '&';
        }
    }
    path
}

fn id(value: Option<&str>) -> Result<String> {
    value
        .and_then(segment)
        .ok_or_else(|| Failure::new("Give a speech or voice ID."))
}

fn upload(opts: &Options) -> Result<(Vec<u8>, &'static str)> {
    let data = opts
        .base64
        .as_deref()
        .filter(|s| !s.is_empty())
        .ok_or_else(|| Failure::new("Give audio as a base64 string."))?;
    base64_decode(data)
        .map(|bytes| (bytes, "audio/wav"))
        .ok_or_else(|| Failure::new("Give valid Base64 audio."))
}

fn json_body(value: &impl Serialize) -> Result<(Vec<u8>, &'static str)> {
    vis_codec::json::to_vec(value)
        .map(|bytes| (bytes, "application/json"))
        .map_err(|_| Failure::new("Cannot write the speech request."))
}

struct Reply {
    status: u16,
    bytes: Vec<u8>,
}

impl Reply {
    fn read<T: DeserializeOwned>(&self) -> Result<T> {
        let wrong = |_| Failure::new("The gateway did not return a valid speech reply.");
        let data: Value = serde_json::from_slice(&self.bytes).map_err(wrong)?;
        if !(200..300).contains(&self.status) {
            let message = refusal(&data);
            let message = message.unwrap_or_else(|| format!("Vis gateway HTTP {}", self.status));
            let mut error = Failure::new(message);
            error.status = Some(self.status);
            return Err(error);
        }
        serde_json::from_value(data).map_err(wrong)
    }

    fn audio(self) -> Result<Value> {
        if self.status == 200 {
            return Ok(audio(&self.bytes));
        }
        self.read::<Value>()?;
        Err(Failure::new("The gateway did not return speech audio."))
    }
}

/// The answer of a transcription.
#[derive(Serialize)]
struct Transcript {
    text: Option<String>,
    speech_spans: Option<Vec<SpeechJobSpeechSpans>>,
}

fn request(method: &str, path: &str, body: Option<(Vec<u8>, &'static str)>) -> Request {
    let mut req = Request::new(method, path).owned_stdio();
    req.headers.insert("x-vis-protocol", PROTOCOL.to_string());
    if let Some((bytes, media_type)) = body {
        req.headers.insert("content-type", media_type);
        req = req.with_body(bytes);
    }
    req
}

impl Route<'_> {
    async fn wait<T>(&self, future: impl Future<Output = T>) -> Result<T> {
        let timed = || Failure::new("The speech request timed out.");
        if Instant::now() >= self.deadline {
            return Err(timed());
        }
        tokio::select! {
            biased;
            () = async {
                if let Some(cancel) = self.cancel {
                    cancel.cancelled().await;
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
        let req = request(method, path, body);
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
            let state: SpeechModelState = self.call(method, path, None).await?.read()?;
            match state.status {
                SpeechModelStatus::Ready => return Ok(()),
                SpeechModelStatus::Failed => {
                    let error = state.error.value().map(String::as_str);
                    return Err(Failure::new(
                        error.unwrap_or("Speech model preparation failed."),
                    ));
                }
                SpeechModelStatus::Absent
                | SpeechModelStatus::Downloading
                | SpeechModelStatus::Unavailable => {}
            }
            self.wait(sleep(Duration::from_millis(250))).await?;
            method = "GET";
        }
    }

    async fn poll_job(&self, path: &str, speak: bool) -> Result<Value> {
        loop {
            let job: SpeechJob = self.call("GET", path, None).await?.read()?;
            if let Some(error) = job.error {
                return Err(Failure::new(error));
            }
            if !job.is_done {
                self.wait(sleep(Duration::from_millis(250))).await?;
                continue;
            }
            if !speak {
                return Ok(json!(Transcript {
                    text: job.text,
                    speech_spans: job.speech_spans,
                }));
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
        let req = request("DELETE", path, None);
        let _ = timeout(Duration::from_secs(1), self.gateway.handle(req)).await;
        value
    }

    async fn run(&self, op: Operation, opts: Options) -> Result<Value> {
        let engine = ("engine", opts.engine.as_deref());
        let voices = "/v1/speech/voices";
        let voice = || {
            let voice = id(opts.voice_id.as_deref())?;
            Ok(query(&format!("{voices}/{voice}"), &[engine]))
        };
        match op {
            Operation::Speak => self.media(true, &opts).await,
            Operation::Transcribe => self.media(false, &opts).await,
            Operation::Voices => {
                let reply = self.call("GET", &query(voices, &[engine]), None).await?;
                Ok(json!(reply.read::<SpeechVoices>()?.voices))
            }
            Operation::AddVoice => {
                let path = query(
                    voices,
                    &[
                        engine,
                        ("name", opts.name.value().map(String::as_str)),
                        ("lang", opts.language.value().map(String::as_str)),
                        ("text", opts.transcript.value().map(String::as_str)),
                    ],
                );
                let reply = self.call("POST", &path, Some(upload(&opts)?)).await?;
                Ok(json!(reply.read::<ImportedVoice>()?.voice))
            }
            Operation::UpdateVoice => {
                let path = voice()?;
                let changes = VoiceEdit {
                    name: opts.name,
                    language: opts.language,
                    text: opts.transcript,
                };
                let reply = self
                    .call("PATCH", &path, Some(json_body(&changes)?))
                    .await?;
                Ok(json!(reply.read::<ImportedVoice>()?.voice))
            }
            Operation::RemoveVoice => {
                let reply = self.call("DELETE", &voice()?, None).await?;
                Ok(json!(
                    reply.status != 404 && reply.read::<Forgotten>()?.is_forgotten
                ))
            }
        }
    }

    /// Speak text or transcribe audio: prepare the model, then wait for the job.
    async fn media(&self, speak: bool, opts: &Options) -> Result<Value> {
        let engine = ("engine", opts.engine.as_deref());
        let base = if speak { "/v1/speech" } else { "/v1/voice" };
        let body = if speak {
            json_body(&SpeechBody::from(opts))?
        } else {
            upload(opts)?
        };
        let model = format!("{base}/model");
        self.prepare(&query(
            &model,
            &[engine, ("voice_id", opts.voice.as_deref())],
        ))
        .await?;
        let keep = opts.preserve_audio.filter(|_| !speak);
        let keep = keep.map(|keep| if keep { "true" } else { "false" });
        let path = query(base, &[engine, ("preserve_audio", keep)]);
        let reply = self.call("POST", &path, Some(body)).await?;
        if speak && reply.status == 200 {
            return reply.audio();
        }
        let job = id(Some(&reply.read::<SpeechJob>()?.id))?;
        self.job(&format!("{base}/jobs/{job}"), speak).await
    }
}

pub(in super::super) async fn call(
    gateway: &Gateway,
    payload: Value,
    cancel: Option<&CallbackCancel>,
) -> HostResult {
    if gateway.services().inference.is_none() {
        return Failure::unavailable();
    }
    let result = async {
        let map = || Failure::new("Give speech options as a map.");
        let (op, opts): (Value, Value) = serde_json::from_value(payload).map_err(|_| map())?;
        if !opts.is_object() {
            return Err(map());
        }
        let op =
            Operation::deserialize(op).map_err(|_| Failure::new("Unknown speech operation."))?;
        let opts: Options =
            shaped(opts).ok_or_else(|| Failure::new("Give valid speech options."))?;
        let seconds = Some(opts.timeout.unwrap_or(600.0))
            .filter(|n| n.is_finite() && *n >= 0.0)
            .ok_or_else(|| Failure::new("Give a finite, nonnegative shell wait in seconds."))?;
        let elapsed =
            Duration::try_from_secs_f64(seconds.mul_add(1000.0, 0.0).ceil().mul_add(0.001, 0.0))
                .map_err(|_| Failure::new("Give a finite, nonnegative shell wait in seconds."))?;
        let deadline = Instant::now()
            .checked_add(elapsed)
            .ok_or_else(|| Failure::new("Give a finite, nonnegative shell wait in seconds."))?;
        Route {
            gateway,
            cancel,
            deadline,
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
    use std::sync::Arc;
    use vis_codec::{base64::base64_encode, lock::Lock};
    use vis_contract::voice::SpeechDirection;
    use vis_gateway_core::{
        Config, Ports,
        ports::{
            Audio, Inference, Readiness, SpeechBatch, SpeechCatalog, SpeechEngine, SpeechModel,
            SpeechWork,
        },
        services::{ApiFuture, Services},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    use vis_testkit::assert_schema;

    const JOB: &str = "00000000-0000-4000-8000-000000000033";

    #[derive(Default)]
    struct Speech {
        calls: Lock<Vec<&'static str>>,
    }

    impl Inference for Speech {
        fn speech_catalog(&self, _: SpeechDirection) -> ApiFuture<'_, SpeechCatalog> {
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
        fn speech_readiness(&self, _: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
            Box::pin(async { Ok(SpeechModelState::new(SpeechModelStatus::Ready)) })
        }
        fn prepare(&self, _: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
            Box::pin(async {
                self.calls.lock().push("prepare");
                Ok(SpeechModelState::new(SpeechModelStatus::Ready))
            })
        }
        fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
            Box::pin(async move {
                assert_eq!((work.text.as_str(), work.seed), ("hello", Some(7)));
                self.calls.lock().push("speak");
                Ok(Audio {
                    bytes: b"fixture wav".to_vec(),
                    media_type: None,
                })
            })
        }
        fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, SpeechJob> {
            Box::pin(async move {
                assert!(matches!(
                    work,
                    SpeechBatch::Transcribe {
                        preserve_audio: true,
                        ..
                    }
                ));
                self.calls.lock().push("submit");
                Ok(SpeechJob::new(JOB.into(), false))
            })
        }
        fn speech_job(&self, id: String) -> ApiFuture<'_, Option<SpeechJob>> {
            Box::pin(async move {
                assert_eq!(id, JOB);
                self.calls.lock().push("read");
                Ok(Some(SpeechJob {
                    direction: Some(SpeechDirection::Transcribe),
                    text: Some("hello".into()),
                    speech_spans: Some(vec![SpeechJobSpeechSpans {
                        start_ms: 100,
                        end_ms: 800,
                    }]),
                    ..SpeechJob::new(JOB.into(), true)
                }))
            })
        }
        fn forget_speech_job(&self, id: String) -> ApiFuture<'_, ()> {
            Box::pin(async move {
                assert_eq!(id, JOB);
                self.calls.lock().push("delete");
                Ok(())
            })
        }
    }

    fn gateway(inference: Option<Arc<dyn Inference>>) -> Gateway {
        Gateway::with_services(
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
            Services {
                inference,
                ..Services::default()
            },
        )
    }

    #[test]
    fn speech_body_keeps_the_spoken_language() {
        let body = |opts: Value| json!(SpeechBody::from(&shaped::<Options>(opts).unwrap()));
        let mut opts = json!({"text":"Cześć","voice":"M1","language":"pl"});
        assert_eq!(body(opts.clone()), opts);
        opts["language"] = Value::Null;
        assert_eq!(body(opts.clone()), json!({"voice":"M1","text":"Cześć"}));
        assert_schema(
            "extension-host",
            "speech_service",
            &json!({"payload":["speak",opts],"result":{"base64":"UklGRg=="}}),
        );
    }

    #[tokio::test]
    async fn speech_workflow_refuses_wrong_options() {
        let gw = gateway(Some(Arc::new(Speech::default())));
        for (payload, expected) in [
            (json!(["speak"]), "Give speech options as a map."),
            (json!(["speak", ["en"]]), "Give speech options as a map."),
            (json!(["sing", {}]), "Unknown speech operation."),
            (json!(["speak", {"voice":5}]), "Give valid speech options."),
            (
                json!(["voices", {"timeout":-1}]),
                "Give a finite, nonnegative shell wait in seconds.",
            ),
            (json!(["transcribe", {}]), "Give audio as a base64 string."),
            (
                json!(["remove-voice", {"voice_id":".."}]),
                "Give a speech or voice ID.",
            ),
        ] {
            let HostResult::Error { error, .. } = call(&gw, payload.clone(), None).await else {
                panic!("expected a refusal: {payload}")
            };
            assert_eq!(error, expected, "{payload}");
        }
    }

    #[tokio::test]
    async fn speech_workflow_returns_a_typed_absence_without_inference() {
        let HostResult::Error {
            error,
            error_data,
            cancelled,
        } = call(&gateway(None), json!(["voices", {}]), None).await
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
        let port = Arc::new(Speech::default());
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
            let result = call(&gw, payload.clone(), None).await;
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
            *port.calls.lock(),
            [
                "prepare", "speak", "prepare", "submit", "read", "read", "delete"
            ]
        );
    }
}
