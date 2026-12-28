//! Speech engines of the configured providers. Each call signs its own
//! request with the provider credentials, which never leave this module.
use super::Routes;
use crate::Definition;
use crate::transport::{Body, before};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::borrow::Cow;
use vis_codec::base64::{base64_decode, base64_encode};
use vis_contract::{
    foreign::{self, object, rows, text, word},
    voice::SpeechDirection,
};
use vis_gateway_core::{
    ApiError,
    ports::{Audio, RemoteSpeech, SpeechEngine, SpeechWork},
    services::ApiFuture,
};
use vis_llm_providers::{
    codec::json_bytes,
    ports::{Headers, HttpRequest, Method},
};

const TIMEOUT_MS: u64 = 120_000;
const MAX_AUDIO_BYTES: usize = 32 * 1024 * 1024;
const BOUNDARY: &str = "vis-speech-3f9c1d7a5e2b";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Api {
    OpenAi,
    ChatGpt,
    DashScope,
}

/// One provider engine: `(provider, model, direction, api, label)`.
const ENGINES: [(&str, &str, SpeechDirection, Api, &str); 5] = [
    (
        "openai",
        "gpt-4o-mini-transcribe",
        SpeechDirection::Transcribe,
        Api::OpenAi,
        "OpenAI GPT-4o mini Transcribe",
    ),
    (
        "openai",
        "gpt-4o-mini-tts",
        SpeechDirection::Synthesize,
        Api::OpenAi,
        "OpenAI GPT-4o mini TTS",
    ),
    (
        "openai-codex",
        "transcribe",
        SpeechDirection::Transcribe,
        Api::ChatGpt,
        "ChatGPT dictation",
    ),
    (
        "alibaba-token-plan",
        "qwen-audio-3.0-asr-flash",
        SpeechDirection::Transcribe,
        Api::DashScope,
        "Qwen Audio ASR Flash",
    ),
    (
        "alibaba-token-plan",
        "qwen-audio-3.0-tts-plus",
        SpeechDirection::Synthesize,
        Api::DashScope,
        "Qwen Audio TTS Plus",
    ),
];

fn engine(id: &str, direction: SpeechDirection) -> Option<(&'static str, &'static str, Api)> {
    let (provider, model) = id.split_once('/')?;
    ENGINES
        .iter()
        .find(|row| row.0 == provider && row.1 == model && row.2 == direction)
        .map(|row| (row.0, row.1, row.3))
}

fn failure(message: impl Into<String>) -> ApiError {
    let message = message.into();
    ApiError::new(502, "provider-speech-failed", message.clone()).public(message)
}

/// The origin and path prefix shared by a provider's speech endpoints.
fn base(api: Api, base_url: &str) -> String {
    let base = base_url.trim_end_matches('/');
    match api {
        Api::OpenAi => base.into(),
        Api::ChatGpt => base.trim_end_matches("/codex").into(),
        Api::DashScope => base
            .trim_end_matches("/compatible-mode/v1")
            .trim_end_matches("/v1")
            .into(),
    }
}

fn multipart(fields: &[(&str, &str)], wav: &[u8]) -> Vec<u8> {
    let mut body = Vec::with_capacity(wav.len().saturating_add(512));
    for (name, value) in fields {
        body.extend_from_slice(
            format!(
                "--{BOUNDARY}\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n{value}\r\n"
            )
            .as_bytes(),
        );
    }
    body.extend_from_slice(
        format!("--{BOUNDARY}\r\nContent-Disposition: form-data; name=\"file\"; filename=\"audio.wav\"\r\nContent-Type: audio/wav\r\n\r\n")
            .as_bytes(),
    );
    body.extend_from_slice(wav);
    body.extend_from_slice(format!("\r\n--{BOUNDARY}--\r\n").as_bytes());
    body
}

fn with_type(mut headers: Headers, content_type: &str) -> Headers {
    headers.retain(|key, _| {
        !key.eq_ignore_ascii_case("content-type") && !key.eq_ignore_ascii_case("accept")
    });
    headers.insert("content-type".into(), content_type.into());
    headers
}

/// The sample rate of a RIFF WAV header, if it has one.
fn wav_rate(wav: &[u8]) -> Option<u32> {
    if !wav.starts_with(b"RIFF") || wav.get(8..12)? != b"WAVE" {
        return None;
    }
    Some(u32::from_le_bytes(wav.get(24..28)?.try_into().ok()?))
}

/// The body of a transcription at DashScope. The field order is the order on the wire.
#[derive(Serialize)]
struct Transcribe<'a> {
    model: &'a str,
    input: Dictation,
    parameters: AudioFormat<'a>,
}

#[derive(Serialize)]
struct Dictation {
    messages: [Spoke; 1],
}

#[derive(Serialize)]
struct Spoke {
    role: &'static str,
    content: [Clip; 1],
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum Clip {
    InputAudio { input_audio: AudioData },
}

/// The recording as a data URL.
#[derive(Serialize)]
struct AudioData {
    data: String,
}

#[derive(Serialize)]
struct AudioFormat<'a> {
    format: &'static str,
    /// The API wants the rate as a text.
    sample_rate: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    language_hints: Option<[&'a str; 1]>,
}

/// The body of a request for speech. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(untagged)]
enum Synthesize<'a> {
    DashScope {
        model: &'a str,
        input: Script<'a>,
    },
    OpenAi {
        model: &'a str,
        input: &'a str,
        voice: &'static str,
        response_format: &'static str,
    },
}

#[derive(Serialize)]
struct Script<'a> {
    text: &'a str,
    voice: &'static str,
    format: &'static str,
}

fn transcribe_request(
    api: Api,
    model: &str,
    base_url: &str,
    headers: Headers,
    wav: &[u8],
    language: Option<&str>,
) -> HttpRequest {
    let base = base(api, base_url);
    let primary = language
        .and_then(|tag| tag.split('-').next())
        .filter(|tag| *tag != "auto");
    match api {
        Api::OpenAi => {
            let mut fields = vec![("model", model), ("response_format", "json")];
            if let Some(language) = primary {
                fields.push(("language", language));
            }
            HttpRequest {
                method: Method::Post,
                url: format!("{base}/audio/transcriptions"),
                headers: with_type(
                    headers,
                    &format!("multipart/form-data; boundary={BOUNDARY}"),
                ),
                body: multipart(&fields, wav),
            }
        }
        Api::ChatGpt => HttpRequest {
            method: Method::Post,
            url: format!("{base}/transcribe"),
            headers: with_type(
                headers,
                &format!("multipart/form-data; boundary={BOUNDARY}"),
            ),
            body: multipart(&[], wav),
        },
        Api::DashScope => {
            let data = format!("data:audio/wav;base64,{}", base64_encode(wav));
            let body = Transcribe {
                model,
                input: Dictation {
                    messages: [Spoke {
                        role: "user",
                        content: [Clip::InputAudio {
                            input_audio: AudioData { data },
                        }],
                    }],
                },
                parameters: AudioFormat {
                    format: "wav",
                    sample_rate: wav_rate(wav).unwrap_or(16_000).to_string(),
                    language_hints: primary.map(|language| [language]),
                },
            };
            HttpRequest {
                method: Method::Post,
                url: format!("{base}/api/v1/services/aigc/multimodal-generation/generation"),
                headers: with_type(headers, "application/json"),
                body: json_bytes(&body),
            }
        }
    }
}

fn synthesize_request(
    api: Api,
    model: &str,
    base_url: &str,
    headers: Headers,
    text: &str,
) -> HttpRequest {
    let base = base(api, base_url);
    let (url, body) = match api {
        Api::DashScope => (
            format!("{base}/api/v1/services/audio/tts/SpeechSynthesizer"),
            Synthesize::DashScope {
                model,
                input: Script {
                    text,
                    voice: "longanlingxin",
                    format: "wav",
                },
            },
        ),
        Api::OpenAi | Api::ChatGpt => (
            format!("{base}/audio/speech"),
            Synthesize::OpenAi {
                model,
                input: text,
                voice: "alloy",
                response_format: "wav",
            },
        ),
    };
    HttpRequest {
        method: Method::Post,
        url,
        headers: with_type(headers, "application/json"),
        body: json_bytes(&body),
    }
}

/// The JSON of an answer. `None` when it is not JSON.
fn answer<'a, T: Deserialize<'a> + Default>(body: &'a [u8]) -> Option<T> {
    foreign::read(str::from_utf8(body).ok()?).ok()
}

/// The error of a provider: `{"error": text}` or `{"error": {"message": text}}`, or a text beside
/// it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Refusal<'a> {
    error: Value,
    #[serde(borrow, deserialize_with = "word")]
    message: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    detail: Option<Cow<'a, str>>,
}

/// The provider's own error text, bounded, or the status.
fn error_text(status: u16, body: &[u8]) -> String {
    let refusal: Refusal<'_> = answer(body).unwrap_or_default();
    let nested: Said<'_> = foreign::view(&refusal.error);
    let detail = nested.message.or(refusal.message).or(refusal.detail);
    let detail = detail.as_deref().or_else(|| refusal.error.as_str());
    let detail = detail.unwrap_or_default();
    let detail: String = detail.chars().take(300).collect();
    if detail.is_empty() {
        format!("The provider answered HTTP {status}.")
    } else {
        format!("The provider answered HTTP {status}: {detail}")
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Said<'a> {
    #[serde(borrow, deserialize_with = "word")]
    message: Option<Cow<'a, str>>,
}

/// A text at the key `text`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Spelled<'a> {
    #[serde(borrow, deserialize_with = "word")]
    text: Option<Cow<'a, str>>,
}

/// The transcript of an OpenAI service is at the top, that of DashScope in `output`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Transcript<'a> {
    #[serde(borrow, deserialize_with = "word")]
    text: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "object")]
    output: Heard<'a>,
}

/// Each DashScope model puts its text in another place.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Heard<'a> {
    #[serde(borrow, deserialize_with = "word")]
    text: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "object")]
    sentence: Spelled<'a>,
    #[serde(deserialize_with = "rows")]
    choices: Vec<Choice>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Choice {
    #[serde(deserialize_with = "object")]
    message: Message,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Message {
    content: Value,
}

impl<'a> Heard<'a> {
    fn text(self) -> Option<Cow<'a, str>> {
        if let Some(text) = self.text.or(self.sentence.text) {
            return Some(text);
        }
        match self.choices.into_iter().next()?.message.content {
            Value::String(text) => Some(text.into()),
            Value::Array(parts) => {
                let parts = parts.iter().map(foreign::view::<Spelled<'_>>);
                let text: String = parts.filter_map(|part| part.text).collect();
                Some(text.into())
            }
            Value::Null | Value::Bool(_) | Value::Number(_) | Value::Object(_) => None,
        }
    }
}

fn transcript(api: Api, body: &[u8]) -> Result<String, ApiError> {
    let reply: Transcript<'_> =
        answer(body).ok_or_else(|| failure("The provider sent a transcript that is not JSON."))?;
    let text = match api {
        Api::OpenAi | Api::ChatGpt => reply.text,
        Api::DashScope => reply.output.text(),
    };
    text.map(|text| text.trim().to_owned())
        .ok_or_else(|| failure("The provider sent no transcript."))
}

/// Where DashScope put the audio: a download URL or inline base64.
enum Spoken {
    Url(String),
    Bytes(Vec<u8>),
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Speech<'a> {
    #[serde(borrow, deserialize_with = "object")]
    output: SpeechOutput<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SpeechOutput<'a> {
    #[serde(borrow, deserialize_with = "object")]
    audio: SpeechAudio<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SpeechAudio<'a> {
    #[serde(borrow, deserialize_with = "text")]
    data: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    url: Option<Cow<'a, str>>,
}

fn dashscope_audio(body: &[u8]) -> Result<Spoken, ApiError> {
    let reply: Speech<'_> =
        answer(body).ok_or_else(|| failure("The provider sent speech that is not JSON."))?;
    let audio = reply.output.audio;
    if !audio.data.is_empty() {
        return base64_decode(&audio.data)
            .map(Spoken::Bytes)
            .ok_or_else(|| failure("The provider sent audio that is not base64."));
    }
    match audio.url {
        Some(url) if url.starts_with("https://") => Ok(Spoken::Url(url.into_owned())),
        Some(_) => Err(failure(
            "The provider sent an audio link that is not HTTPS.",
        )),
        None => Err(failure("The provider sent no audio.")),
    }
}

async fn bounded(mut body: Body) -> Result<Vec<u8>, ApiError> {
    let mut bytes = Vec::new();
    while let Some(chunk) = body.next().await {
        let chunk = chunk.map_err(|_| failure("The provider connection failed."))?;
        if bytes.len().saturating_add(chunk.len()) > MAX_AUDIO_BYTES {
            return Err(failure("The provider answer is too large."));
        }
        bytes.extend_from_slice(&chunk);
    }
    Ok(bytes)
}

impl Routes {
    async fn send(&self, request: HttpRequest) -> Result<(u16, Vec<u8>), ApiError> {
        let exchange = async {
            let response = self
                .http
                .send(request)
                .await
                .map_err(|_| failure("The provider could not be reached."))?;
            let status = response.status;
            Ok((status, bounded(Body(response)).await?))
        };
        before(self.time.as_ref(), TIMEOUT_MS, exchange)
            .await
            .map_err(|()| failure("The provider did not answer in time."))?
    }

    /// The base URL and signed headers of `provider`.
    async fn signed(&self, provider: &str) -> Result<(String, Headers), ApiError> {
        let def: Definition = self.lookup(provider).ok_or_else(|| {
            ApiError::new(
                409,
                "provider-not-configured",
                "Configure the speech provider first.",
            )
            .public("Configure the speech provider first.")
        })?;
        let resolved = self
            .usage_credentials(&def, None, None)
            .await
            .ok_or_else(|| {
                ApiError::new(401, "provider-sign-in", "Sign in to the speech provider.")
                    .public("Sign in to the speech provider.")
            })?;
        let facts = def.facts(def.preset_or_custom().style, &resolved);
        Ok((facts.base_url, facts.headers))
    }

    async fn checked(&self, request: HttpRequest) -> Result<Vec<u8>, ApiError> {
        let (status, body) = self.send(request).await?;
        if (200..300).contains(&status) {
            Ok(body)
        } else {
            Err(failure(error_text(status, &body)))
        }
    }
}

impl RemoteSpeech for Routes {
    fn engines(&self, direction: SpeechDirection) -> Vec<SpeechEngine> {
        let configured = self.definitions();
        ENGINES
            .iter()
            .filter(|row| row.2 == direction && configured.iter().any(|def| def.id == row.0))
            .map(|row| SpeechEngine {
                id: format!("{}/{}", row.0, row.1),
                label: row.4.into(),
                voice_import: false,
            })
            .collect()
    }

    fn transcribe(
        &self,
        engine_id: String,
        wav: Vec<u8>,
        language: Option<String>,
    ) -> ApiFuture<'_, String> {
        Box::pin(async move {
            let (provider, model, api) = engine(&engine_id, SpeechDirection::Transcribe)
                .ok_or_else(|| failure("Select a known provider speech engine."))?;
            let (base_url, headers) = self.signed(provider).await?;
            let request =
                transcribe_request(api, model, &base_url, headers, &wav, language.as_deref());
            transcript(api, &self.checked(request).await?)
        })
    }

    fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
        Box::pin(async move {
            let (provider, model, api) = engine(&work.engine, SpeechDirection::Synthesize)
                .ok_or_else(|| failure("Select a known provider speech engine."))?;
            let (base_url, headers) = self.signed(provider).await?;
            let body = self
                .checked(synthesize_request(
                    api, model, &base_url, headers, &work.text,
                ))
                .await?;
            let bytes = match api {
                Api::DashScope => match dashscope_audio(&body)? {
                    Spoken::Bytes(bytes) => bytes,
                    // A signed, short-lived link: fetch it without our credentials.
                    Spoken::Url(url) => {
                        self.checked(HttpRequest {
                            method: Method::Get,
                            url,
                            headers: Headers::new(),
                            body: Vec::new(),
                        })
                        .await?
                    }
                },
                Api::OpenAi | Api::ChatGpt => body,
            };
            Ok(Audio {
                bytes,
                media_type: Some("audio/wav".into()),
            })
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn auth() -> Headers {
        Headers::from([
            ("authorization".into(), "Bearer t".into()),
            ("content-type".into(), "text/event-stream".into()),
        ])
    }

    fn wav(rate: u32) -> Vec<u8> {
        let mut wav = b"RIFF\0\0\0\0WAVEfmt ".to_vec();
        wav.extend_from_slice(&[16, 0, 0, 0, 1, 0, 1, 0]);
        wav.extend_from_slice(&rate.to_le_bytes());
        wav.extend_from_slice(&[0; 8]);
        wav
    }

    #[test]
    fn engine_ids_name_provider_model_and_direction() {
        assert_eq!(
            engine("openai/gpt-4o-mini-transcribe", SpeechDirection::Transcribe),
            Some(("openai", "gpt-4o-mini-transcribe", Api::OpenAi))
        );
        assert_eq!(
            engine("openai/gpt-4o-mini-transcribe", SpeechDirection::Synthesize),
            None
        );
        assert_eq!(engine("gigaam-local", SpeechDirection::Transcribe), None);
        assert_eq!(
            engine("openai-codex/transcribe", SpeechDirection::Transcribe).map(|e| e.2),
            Some(Api::ChatGpt)
        );
    }

    #[test]
    fn openai_transcription_is_signed_multipart_with_a_language() {
        let request = transcribe_request(
            Api::OpenAi,
            "gpt-4o-mini-transcribe",
            "https://api.openai.com/v1/",
            auth(),
            b"WAVDATA",
            Some("pl-PL"),
        );
        assert_eq!(
            request.url,
            "https://api.openai.com/v1/audio/transcriptions"
        );
        assert_eq!(request.headers["authorization"], "Bearer t");
        assert_eq!(
            request.headers["content-type"],
            format!("multipart/form-data; boundary={BOUNDARY}")
        );
        let body = String::from_utf8_lossy(&request.body);
        assert!(body.contains("name=\"model\"\r\n\r\ngpt-4o-mini-transcribe\r\n"));
        assert!(body.contains("name=\"language\"\r\n\r\npl\r\n"));
        assert!(
            body.contains("filename=\"audio.wav\"\r\nContent-Type: audio/wav\r\n\r\nWAVDATA\r\n")
        );
        assert!(body.ends_with(&format!("--{BOUNDARY}--\r\n")));
    }

    #[test]
    fn chatgpt_dictation_posts_the_file_beside_the_codex_path() {
        let request = transcribe_request(
            Api::ChatGpt,
            "transcribe",
            "https://chatgpt.com/backend-api/codex",
            auth(),
            b"W",
            Some("auto"),
        );
        assert_eq!(request.url, "https://chatgpt.com/backend-api/transcribe");
        let body = String::from_utf8_lossy(&request.body);
        assert!(!body.contains("name=\"model\""));
        assert!(body.contains("name=\"file\""));
    }

    #[test]
    fn dashscope_transcription_sends_inline_audio_and_rate() {
        let request = transcribe_request(
            Api::DashScope,
            "qwen-audio-3.0-asr-flash",
            "https://token-plan.ap-southeast-1.maas.aliyuncs.com/compatible-mode/v1",
            auth(),
            &wav(24_000),
            Some("de"),
        );
        assert_eq!(
            request.url,
            "https://token-plan.ap-southeast-1.maas.aliyuncs.com/api/v1/services/aigc/multimodal-generation/generation"
        );
        assert_eq!(request.headers["content-type"], "application/json");
        let audio = base64_encode(&wav(24_000));
        assert!(audio.starts_with("UklGR"));
        let start = r#"{"model":"qwen-audio-3.0-asr-flash","input":{"messages":[{"role":"user","content":[{"type":"input_audio","input_audio":{"data":"data:audio/wav;base64,"#;
        let end = r#""}}]}]},"parameters":{"format":"wav","sample_rate":"24000","language_hints":["de"]}}"#;
        let body = String::from_utf8(request.body).unwrap();
        assert_eq!(body, format!("{start}{audio}{end}"));
    }

    #[test]
    fn synthesis_asks_for_wav() {
        let openai = synthesize_request(
            Api::OpenAi,
            "gpt-4o-mini-tts",
            "https://api.openai.com/v1",
            auth(),
            "Cześć",
        );
        assert_eq!(openai.url, "https://api.openai.com/v1/audio/speech");
        assert_eq!(
            String::from_utf8(openai.body).unwrap(),
            r#"{"model":"gpt-4o-mini-tts","input":"Cześć","voice":"alloy","response_format":"wav"}"#
        );
        let qwen = synthesize_request(
            Api::DashScope,
            "qwen-audio-3.0-tts-plus",
            "https://h/compatible-mode/v1",
            auth(),
            "Hi",
        );
        assert_eq!(
            qwen.url,
            "https://h/api/v1/services/audio/tts/SpeechSynthesizer"
        );
        assert_eq!(
            String::from_utf8(qwen.body).unwrap(),
            r#"{"model":"qwen-audio-3.0-tts-plus","input":{"text":"Hi","voice":"longanlingxin","format":"wav"}}"#
        );
    }

    #[test]
    fn transcripts_and_errors_are_read_from_each_provider_shape() {
        assert_eq!(
            transcript(Api::OpenAi, br#"{"text":" hej "}"#).unwrap(),
            "hej"
        );
        assert_eq!(
            transcript(Api::DashScope, br#"{"output":{"sentence":{"text":"a"}}}"#).unwrap(),
            "a"
        );
        assert_eq!(
            transcript(
                Api::DashScope,
                br#"{"output":{"choices":[{"message":{"content":[{"text":"x"},{"text":"y"}]}}]}}"#
            )
            .unwrap(),
            "xy"
        );
        assert!(transcript(Api::OpenAi, b"{}").is_err());
        assert_eq!(
            error_text(429, br#"{"error":{"message":"slow down"}}"#),
            "The provider answered HTTP 429: slow down"
        );
        assert_eq!(
            error_text(500, b"<html>"),
            "The provider answered HTTP 500."
        );
    }

    #[test]
    fn dashscope_audio_is_inline_or_an_https_link() {
        assert!(
            matches!(dashscope_audio(br#"{"output":{"audio":{"data":"UklGRg=="}}}"#), Ok(Spoken::Bytes(b)) if b == b"RIFF")
        );
        assert!(matches!(
            dashscope_audio(br#"{"output":{"audio":{"url":"https://x/a.wav","data":""}}}"#),
            Ok(Spoken::Url(_))
        ));
        assert!(dashscope_audio(br#"{"output":{"audio":{"url":"http://x/a.wav"}}}"#).is_err());
    }
}
