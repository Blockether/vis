//! Speech engines of the configured providers. Each call signs its own
//! request with the provider credentials, which never leave this module.
use super::Routes;
use crate::Definition;
use crate::transport::{Body, before};
use serde_json::{Value, json};
use vis_codec::base64::{base64_decode, base64_encode};
use vis_gateway_core::{
    ApiError,
    ports::{Audio, Direction, RemoteSpeech, SpeechEngine, SpeechWork},
    services::ApiFuture,
};
use vis_llm_providers::ports::{Headers, HttpRequest, Method};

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
const ENGINES: [(&str, &str, Direction, Api, &str); 5] = [
    (
        "openai",
        "gpt-4o-mini-transcribe",
        Direction::Transcribe,
        Api::OpenAi,
        "OpenAI GPT-4o mini Transcribe",
    ),
    (
        "openai",
        "gpt-4o-mini-tts",
        Direction::Synthesize,
        Api::OpenAi,
        "OpenAI GPT-4o mini TTS",
    ),
    (
        "openai-codex",
        "transcribe",
        Direction::Transcribe,
        Api::ChatGpt,
        "ChatGPT dictation",
    ),
    (
        "alibaba-token-plan",
        "qwen-audio-3.0-asr-flash",
        Direction::Transcribe,
        Api::DashScope,
        "Qwen Audio ASR Flash",
    ),
    (
        "alibaba-token-plan",
        "qwen-audio-3.0-tts-plus",
        Direction::Synthesize,
        Api::DashScope,
        "Qwen Audio TTS Plus",
    ),
];

fn engine(id: &str, direction: Direction) -> Option<(&'static str, &'static str, Api)> {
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
            let mut parameters = json!({"format": "wav",
                "sample_rate": wav_rate(wav).unwrap_or(16_000).to_string()});
            if let Some(language) = primary
                && let Some(fields) = parameters.as_object_mut()
            {
                fields.insert("language_hints".into(), json!([language]));
            }
            let audio = format!("data:audio/wav;base64,{}", base64_encode(wav));
            let body = json!({"model": model,
                "input": {"messages": [{"role": "user", "content": [
                    {"type": "input_audio", "input_audio": {"data": audio}}]}]},
                "parameters": parameters});
            HttpRequest {
                method: Method::Post,
                url: format!("{base}/api/v1/services/aigc/multimodal-generation/generation"),
                headers: with_type(headers, "application/json"),
                body: body.to_string().into_bytes(),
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
            json!({"model": model, "input": {"text": text, "voice": "longanlingxin", "format": "wav"}}),
        ),
        Api::OpenAi | Api::ChatGpt => (
            format!("{base}/audio/speech"),
            json!({"model": model, "input": text, "voice": "alloy", "response_format": "wav"}),
        ),
    };
    HttpRequest {
        method: Method::Post,
        url,
        headers: with_type(headers, "application/json"),
        body: body.to_string().into_bytes(),
    }
}

/// The provider's own error text, bounded, or the status.
fn error_text(status: u16, body: &[u8]) -> String {
    let value: Value = serde_json::from_slice(body).unwrap_or_default();
    let detail = ["/error/message", "/message", "/detail", "/error"]
        .into_iter()
        .find_map(|path| value.pointer(path)?.as_str())
        .unwrap_or_default();
    let detail: String = detail.chars().take(300).collect();
    if detail.is_empty() {
        format!("The provider answered HTTP {status}.")
    } else {
        format!("The provider answered HTTP {status}: {detail}")
    }
}

fn dashscope_text(output: &Value) -> Option<String> {
    let sentence = &output["sentence"];
    let whole = output["text"]
        .as_str()
        .or_else(|| sentence["text"].as_str());
    if let Some(text) = whole {
        return Some(text.to_owned());
    }
    let content = output["choices"].get(0)?.pointer("/message/content")?;
    if let Some(text) = content.as_str() {
        return Some(text.to_owned());
    }
    let parts = content.as_array()?;
    Some(
        parts
            .iter()
            .filter_map(|part| part["text"].as_str())
            .collect(),
    )
}

fn transcript(api: Api, body: &[u8]) -> Result<String, ApiError> {
    let value: Value = serde_json::from_slice(body)
        .map_err(|_| failure("The provider sent a transcript that is not JSON."))?;
    let text = match api {
        Api::OpenAi | Api::ChatGpt => value.get("text").and_then(Value::as_str).map(str::to_owned),
        Api::DashScope => value.get("output").and_then(dashscope_text),
    };
    text.map(|text| text.trim().to_owned())
        .ok_or_else(|| failure("The provider sent no transcript."))
}

/// Where DashScope put the audio: a download URL or inline base64.
enum Spoken {
    Url(String),
    Bytes(Vec<u8>),
}

fn dashscope_audio(body: &[u8]) -> Result<Spoken, ApiError> {
    let value: Value = serde_json::from_slice(body)
        .map_err(|_| failure("The provider sent speech that is not JSON."))?;
    let audio = value.pointer("/output/audio").unwrap_or(&Value::Null);
    if let Some(data) = audio["data"].as_str().filter(|data| !data.is_empty()) {
        return base64_decode(data)
            .map(Spoken::Bytes)
            .ok_or_else(|| failure("The provider sent audio that is not base64."));
    }
    match audio["url"].as_str() {
        Some(url) if url.starts_with("https://") => Ok(Spoken::Url(url.into())),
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
    fn engines(&self, direction: Direction) -> Vec<SpeechEngine> {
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
            let (provider, model, api) = engine(&engine_id, Direction::Transcribe)
                .ok_or_else(|| failure("Select a known provider speech engine."))?;
            let (base_url, headers) = self.signed(provider).await?;
            let request =
                transcribe_request(api, model, &base_url, headers, &wav, language.as_deref());
            transcript(api, &self.checked(request).await?)
        })
    }

    fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
        Box::pin(async move {
            let (provider, model, api) = engine(&work.engine, Direction::Synthesize)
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
            engine("openai/gpt-4o-mini-transcribe", Direction::Transcribe),
            Some(("openai", "gpt-4o-mini-transcribe", Api::OpenAi))
        );
        assert_eq!(
            engine("openai/gpt-4o-mini-transcribe", Direction::Synthesize),
            None
        );
        assert_eq!(engine("gigaam-local", Direction::Transcribe), None);
        assert_eq!(
            engine("openai-codex/transcribe", Direction::Transcribe).map(|e| e.2),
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
        let body: Value = serde_json::from_slice(&request.body).unwrap();
        assert_eq!(body["parameters"]["sample_rate"], "24000");
        assert_eq!(body["parameters"]["language_hints"], json!(["de"]));
        let data = body["input"]["messages"][0]["content"][0]["input_audio"]["data"]
            .as_str()
            .unwrap();
        assert!(data.starts_with("data:audio/wav;base64,UklGR"));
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
        let body: Value = serde_json::from_slice(&openai.body).unwrap();
        assert_eq!(body["response_format"], "wav");
        assert_eq!(body["input"], "Cześć");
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
        let body: Value = serde_json::from_slice(&qwen.body).unwrap();
        assert_eq!(body["input"]["format"], "wav");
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
