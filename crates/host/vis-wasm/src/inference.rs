//! The browser host sends work to the dedicated inference Worker.

mod registry;

use js_sys::{Function, Promise, Uint8Array};
use serde_json::{Value, json};
use vis_core::{
    ApiError,
    ports::{
        Audio, DecisionFuture, DecisionRefusal, Direction, Inference, JobUpdates, LocalDecision,
        Precision, QuestionKind, Residency, ResidencyState, SpeechBatch, SpeechCatalog,
        SpeechEngine, SpeechModel, SpeechWork, VoiceClip,
    },
    services::ApiFuture,
};
use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_futures::JsFuture;

#[derive(Clone, Debug)]
pub(crate) struct BrowserInference(pub(crate) Function);

const LAYA: &str = "laya-typed-decisions";
const GLINER: &str = "gliner2.5-small";

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "engine-unavailable",
        "The browser model worker is not available.",
    )
}

fn request(model: SpeechModel) -> Value {
    json!({"engine":model.engine,"voice":model.voice,"license_accepted":model.license_accepted})
}

fn synthesis(work: SpeechWork) -> Value {
    json!({"direction":"synthesize","engine":work.engine,"voice":work.voice,"text":work.text,"seed":work.seed})
}

impl BrowserInference {
    async fn call(
        &self,
        op: &str,
        data: Value,
        bytes: Option<Vec<u8>>,
    ) -> Result<JsValue, ApiError> {
        let bytes = bytes
            .as_deref()
            .map_or(JsValue::UNDEFINED, |bytes| Uint8Array::from(bytes).into());
        let promise = self
            .0
            .call3(
                &JsValue::UNDEFINED,
                &op.into(),
                &data.to_string().into(),
                &bytes,
            )
            .map_err(|_| unavailable())?;
        JsFuture::from(Promise::resolve(&promise))
            .await
            .map_err(|_| unavailable())
    }

    async fn value(
        &self,
        op: &str,
        data: Value,
        bytes: Option<Vec<u8>>,
    ) -> Result<Value, ApiError> {
        let text = self
            .call(op, data, bytes)
            .await?
            .as_string()
            .ok_or_else(unavailable)?;
        serde_json::from_str(&text).map_err(|_| unavailable())
    }

    async fn audio(&self, op: &str, data: Value) -> Result<Option<Audio>, ApiError> {
        let value = self.call(op, data, None).await?;
        if value.is_null() {
            return Ok(None);
        }
        let bytes = value
            .dyn_into::<Uint8Array>()
            .map_err(|_| unavailable())?
            .to_vec();
        Ok(Some(Audio {
            bytes,
            media_type: Some("audio/wav".into()),
        }))
    }
}

#[cfg(feature = "browser-turns")]
impl BrowserInference {
    pub(crate) async fn recognize(&self, pcm: &[i16]) -> Result<String, ApiError> {
        let bytes = pcm.iter().flat_map(|sample| sample.to_le_bytes()).collect();
        let row = self
            .value(
                "recognize-pcm",
                json!({"engine":"parakeet-local"}),
                Some(bytes),
            )
            .await?;
        row["text"]
            .as_str()
            .map(str::to_owned)
            .ok_or_else(unavailable)
    }

    pub(crate) async fn voice_readiness(&self) -> vis_core::ports::LiveReadiness {
        let status =
            |engine, voice| self.value("status", json!({"engine":engine,"voice":voice}), None);
        let (asr, tts) = futures_util::future::join(
            status("parakeet-local", None),
            status("pocket-tts-local", Some("alba")),
        )
        .await;
        let ready =
            |row: Result<Value, ApiError>| row.is_ok_and(|value| value["status"] == "ready");
        vis_core::ports::LiveReadiness {
            asr: ready(asr),
            tts: ready(tts),
        }
    }
}

impl Inference for BrowserInference {
    #[cfg(feature = "browser-turns")]
    fn live_readiness(&self) -> ApiFuture<'_, vis_core::ports::LiveReadiness> {
        Box::pin(async { Ok(self.voice_readiness().await) })
    }

    fn speech_catalog(&self, direction: Direction) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async move {
            let engines = match direction {
                Direction::Transcribe => &[
                    ("parakeet-local", "Parakeet (local)"),
                    ("vibevoice-asr-local", "VibeVoice ASR (local)"),
                ][..],
                Direction::Synthesize => &[
                    ("piper-local", "Piper (local)"),
                    ("pocket-tts-local", "Pocket TTS (local)"),
                    ("vibevoice-local", "VibeVoice (local)"),
                    ("qwen3-tts-local", "Qwen3-TTS (local)"),
                ],
            }
            .iter()
            .map(|(id, label)| SpeechEngine {
                id: (*id).into(),
                label: (*label).into(),
                // Both engines use the same local clip store. Qwen synthesis
                // is unavailable, but its clip routes do not need the decoder.
                voice_import: matches!(*id, "pocket-tts-local" | "qwen3-tts-local"),
            })
            .collect::<Vec<_>>();
            Ok(SpeechCatalog {
                selected: engines.first().map(|e| e.id.clone()),
                engines,
            })
        })
    }

    fn speech_readiness(&self, model: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async move { self.value("status", request(model), None).await })
    }

    fn prepare(&self, model: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async move { self.value("prepare", request(model), None).await })
    }

    fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let (data, bytes) = match work {
                SpeechBatch::Transcribe { engine, wav } => {
                    (json!({"direction":"transcribe","engine":engine}), Some(wav))
                }
                SpeechBatch::Synthesize(work) => (synthesis(work), None),
            };
            let result = self.value("submit", data, bytes).await?;
            if let Some(reason) = result["unavailable"].as_str() {
                return Err(unavailable().public(reason));
            }
            Ok(result)
        })
    }

    fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
        Box::pin(async move {
            self.audio("synthesize", synthesis(work))
                .await?
                .ok_or_else(unavailable)
        })
    }

    fn speech_job(&self, id: String) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            let row = self.value("job", json!({"id":id}), None).await?;
            Ok((!row.is_null()).then_some(row))
        })
    }

    fn forget_speech_job(&self, id: String) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            self.value("forget", json!({"id":id}), None)
                .await
                .map(|_| ())
        })
    }

    fn job_audio(&self, id: String) -> ApiFuture<'_, Option<Audio>> {
        Box::pin(async move { self.audio("audio", json!({"id":id})).await })
    }

    fn job_updates(&self, id: String) -> ApiFuture<'_, JobUpdates> {
        Box::pin(async move {
            let updates = futures_util::stream::unfold(
                Some((self.clone(), id, Value::Null)),
                |state| async move {
                    let (port, id, revision) = state?;
                    let update = port
                        .value("next", json!({"id":id,"revision":revision}), None)
                        .await
                        .ok()?;
                    if update.is_null() {
                        return None;
                    }
                    let terminal = update["row"]["is_done"] == true;
                    let next = (!terminal).then(|| (port, id, update["revision"].clone()));
                    Some((update["row"].clone(), next))
                },
            );
            Ok(Box::pin(updates) as JobUpdates)
        })
    }

    fn voices(&self, engine: String) -> ApiFuture<'_, Vec<Value>> {
        Box::pin(async move {
            let result = self.value("voices", json!({"engine":engine}), None).await?;
            result.as_array().cloned().ok_or_else(unavailable)
        })
    }

    fn import_voice(&self, _engine: String, clip: VoiceClip) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let row = self
                .value(
                    "import-clip",
                    json!({"name":clip.name,"language":clip.language,"text":clip.text}),
                    Some(clip.bytes),
                )
                .await?;
            if let Some(message) = row["invalid"].as_str() {
                return Err(ApiError::new(400, "invalid-voice-clip", message));
            }
            Ok(row)
        })
    }

    fn update_voice(
        &self,
        _engine: String,
        id: String,
        changes: Value,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            let row = self
                .value("edit-clip", json!({"id":id,"changes":changes}), None)
                .await?;
            Ok((!row.is_null()).then_some(row))
        })
    }

    fn forget_voice(&self, _engine: String, id: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            self.value("forget-clip", json!({"id":id}), None)
                .await?
                .as_bool()
                .ok_or_else(unavailable)
        })
    }

    fn voice_sample(&self, engine: String, id: String) -> ApiFuture<'_, Option<Audio>> {
        Box::pin(async move {
            self.audio("sample-clip", json!({"engine":engine,"id":id}))
                .await
        })
    }

    fn decision_residency(&self, model: String, precision: Precision) -> ApiFuture<'_, Residency> {
        Box::pin(async move {
            let flag = match precision {
                Precision::Int8 if model == LAYA => {
                    self.value("decision-state", Value::Null, None).await?
                }
                Precision::Fp32 if model == GLINER || model.starts_with("sha256-") => {
                    self.value("decision-gliner-state", json!({"model":model}), None)
                        .await?
                }
                _ => return Ok(Residency::default()),
            };
            Ok(Residency {
                installed: flag != 0,
                state: match flag.as_u64() {
                    Some(2) => ResidencyState::Loading,
                    Some(3) => ResidencyState::Ready,
                    _ => ResidencyState::Cold,
                },
            })
        })
    }

    fn decide(&self, work: LocalDecision) -> DecisionFuture<'_, Value> {
        Box::pin(async move {
            let op = match (work.model_id.as_str(), work.precision) {
                (LAYA, Precision::Int8) => "decide",
                (GLINER, Precision::Fp32) => "decision-gliner",
                _ => return Err(DecisionRefusal::ModelNotInstalled),
            };
            let questions: Vec<_> = work.input.questions.into_iter().map(|question| {
                let kind = match question.kind {
                    QuestionKind::Choice => "choice",
                    QuestionKind::Score => "score",
                    QuestionKind::Noul => "noul",
                };
                json!({"id":question.id,"kind":kind,"instructions":question.instructions,"criteria":question.criteria})
            }).collect();
            let data = json!({"model":work.input.model,"model_id":work.model_id,"model_ref":work.model_ref,"revision":work.revision,
                "state":work.input.state_text,"questions":questions});
            let error = || {
                DecisionRefusal::Unavailable(
                    "The browser decision engine did not return an answer.".into(),
                )
            };
            let mut result = self.value(op, data, None).await.map_err(|_| error())?;
            if let (Some(input_tokens), Some(max_input_tokens)) = (
                result["input_tokens"].as_u64(),
                result["max_input_tokens"].as_u64(),
            ) {
                return Err(DecisionRefusal::InputTooLong {
                    input_tokens,
                    max_input_tokens,
                });
            }
            if result["invalid"] == true {
                return Err(DecisionRefusal::InvalidRequest);
            }
            if result["absent"] == true {
                return Err(DecisionRefusal::ModelNotInstalled);
            }
            let answer = result["answer"].take();
            if !answer.is_object() {
                return Err(error());
            }
            Ok(answer)
        })
    }
}
