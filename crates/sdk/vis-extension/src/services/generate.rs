//! Generate text with an installed local model.

use super::gateway::request;
use crate::{CallContext, Error, Result, base64};
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Engine used to run a local generation model.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum GenerationBackendId {
    #[serde(rename = "llama.cpp")]
    LlamaCpp,
    #[serde(rename = "mlx")]
    Mlx,
}

/// Local engine readiness and detected devices.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct GenerationBackend {
    pub id: GenerationBackendId,
    pub available: bool,
    pub media: bool,
    pub devices: Vec<String>,
    #[serde(deserialize_with = "Deserialize::deserialize")]
    pub reason: Option<String>,
}

#[derive(Deserialize)]
struct GenerationCatalog {
    models: Vec<GenerationModel>,
    backends: Vec<GenerationBackend>,
}

/// One installed model and its backend.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct GenerationModel {
    pub id: String,
    pub projector: bool,
    pub backend: GenerationBackendId,
    /// The backend is ready. This does not test the model weights.
    pub available: bool,
}

/// Generated text and the number of input and output tokens.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Generation {
    pub text: String,
    pub prompt_tokens: u64,
    pub generated_tokens: u64,
}

/// A single prompt with optional images or audio.
#[derive(Clone, Debug, Serialize)]
pub struct Generate {
    model: String,
    prompt: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    max_tokens: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    temperature: Option<f64>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    images: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    audio: Option<String>,
}

impl Generate {
    /// Choose a model ID from [`CallContext::generation_models`], not a path.
    #[must_use]
    pub fn new(model: impl Into<String>) -> Self {
        Self {
            model: model.into(),
            prompt: String::new(),
            max_tokens: None,
            temperature: None,
            images: Vec::new(),
            audio: None,
        }
    }

    /// Set the required prompt (up to 65,536 bytes).
    #[must_use]
    pub fn prompt(mut self, prompt: impl Into<String>) -> Self {
        self.prompt = prompt.into();
        self
    }

    /// Limit output to 1–2048 tokens. Defaults to 256.
    #[must_use]
    pub fn max_tokens(mut self, limit: u32) -> Self {
        self.max_tokens = Some(limit);
        self
    }

    /// Set the sampling temperature from 0 to 2. Defaults to 0.
    #[must_use]
    pub fn temperature(mut self, temperature: f64) -> Self {
        self.temperature = Some(temperature);
        self
    }

    /// Append a PNG in request order. Up to four images, without audio.
    #[must_use]
    pub fn png(mut self, bytes: &[u8]) -> Self {
        self.images
            .push(format!("data:image/png;base64,{}", base64::encode(bytes)));
        self
    }

    /// Append a JPEG in request order.
    #[must_use]
    pub fn jpeg(mut self, bytes: &[u8]) -> Self {
        self.images
            .push(format!("data:image/jpeg;base64,{}", base64::encode(bytes)));
        self
    }

    /// Set a WAV recording, without images.
    #[must_use]
    pub fn wav(mut self, bytes: &[u8]) -> Self {
        self.audio = Some(format!("data:audio/wav;base64,{}", base64::encode(bytes)));
        self
    }

    fn body(self) -> Result<Value> {
        if !(1..=64).contains(&self.model.len())
            || !self
                .model
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'))
            || self.prompt.len() > 65_536
            || self.prompt.trim().is_empty()
            || self.prompt.contains('\0')
            || self.max_tokens.is_some_and(|n| !(1..=2048).contains(&n))
            || self.temperature.is_some_and(|t| !(0.0..=2.0).contains(&t))
            || self.images.len() > 4
            || (self.audio.is_some() && !self.images.is_empty())
        {
            return Err(Error::BadArguments);
        }
        serde_json::to_value(self).map_err(|_| Error::BadArguments)
    }
}

impl CallContext {
    /// Generate text from a prompt and optional media on the local gateway.
    pub async fn generate(&self, input: Generate) -> Result<Generation> {
        let reply = request(
            self,
            "POST",
            "/v1/generate".into(),
            None,
            Some(input.body()?),
        )
        .await?;
        serde_json::from_value(reply).map_err(|_| Error::InvalidResult)
    }

    async fn generation_catalog(&self) -> Result<GenerationCatalog> {
        let reply = request(self, "GET", "/v1/generate/models".into(), None, None).await?;
        serde_json::from_value(reply).map_err(|_| Error::InvalidResult)
    }

    /// List installed models, including those whose backend is unavailable.
    pub async fn generation_models(&self) -> Result<Vec<GenerationModel>> {
        Ok(self.generation_catalog().await?.models)
    }

    /// List local generation backends and their detected devices.
    pub async fn generation_backends(&self) -> Result<Vec<GenerationBackend>> {
        Ok(self.generation_catalog().await?.backends)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn validates_ids_prompts_and_sampling_before_the_gateway_call() {
        for id in ["", "../model", "file.gguf", "ą", &"a".repeat(65)] {
            assert!(Generate::new(id).prompt("hello").body().is_err());
        }
        let input = Generate::new("A-1_".repeat(16)).prompt("é".repeat(32_768));
        for invalid in [
            input.clone().prompt(" \n"),
            input.clone().prompt("a\0b"),
            input.clone().prompt("é".repeat(32_769)),
            input.clone().max_tokens(0),
            input.clone().max_tokens(2049),
            input.clone().temperature(-0.1),
            input.clone().temperature(2.1),
            input.clone().temperature(f64::NAN),
        ] {
            assert!(matches!(invalid.body(), Err(Error::BadArguments)));
        }
        assert!(input.clone().max_tokens(1).temperature(0.0).body().is_ok());
        assert!(input.max_tokens(2048).temperature(2.0).body().is_ok());
    }

    #[test]
    fn accepts_four_images_but_not_more_or_with_audio() {
        let input = (0..4).fold(Generate::new("vl").prompt("describe"), |r, _| r.png(b"png"));
        assert!(input.clone().body().is_ok());
        assert!(input.clone().jpeg(b"jpeg").body().is_err());
        assert!(input.wav(b"wav").body().is_err());
    }
}
