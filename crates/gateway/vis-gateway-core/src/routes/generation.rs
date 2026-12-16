//! Text generation with installed local models.
mod limits;

use super::inference_media::{self, MAX_BODY};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    ports::{Inference, LocalGeneration},
    services::ApiFuture,
};
use serde_json::Value;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/generate/models", models),
    (Method::Post, "/v1/generate", generate),
];

fn engine(g: &Gateway) -> Result<&dyn Inference, ApiError> {
    g.services().inference.as_deref().ok_or_else(|| {
        ApiError::new(
            503,
            "engine-unavailable",
            "The model engine is not available",
        )
    })
}

fn models<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move { Ok(Response::json(200, &engine(g)?.generation_models().await?)) })
}

fn input(bytes: &[u8]) -> Option<LocalGeneration> {
    let body: Value = serde_json::from_slice(bytes).ok()?;
    let fields = body.as_object()?;
    if fields.keys().any(|key| {
        !matches!(
            key.as_str(),
            "model" | "prompt" | "max_tokens" | "temperature" | "images" | "audio"
        )
    }) {
        return None;
    }
    let model = fields.get("model")?.as_str()?;
    let prompt = fields.get("prompt")?.as_str()?;
    if !(1..=64).contains(&model.len())
        || !model
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'))
        || prompt.trim().is_empty()
        || prompt.len() > 65536
        || prompt.contains('\0')
    {
        return None;
    }
    let tokens = fields
        .get("max_tokens")
        .unwrap_or(&Value::from(256))
        .as_u64()?;
    let temperature = fields
        .get("temperature")
        .unwrap_or(&Value::from(0))
        .as_f64()?;
    if !(1..=2048).contains(&tokens) || !(0.0..=2.0).contains(&temperature) {
        return None;
    }
    let (media, audio) = match (fields.get("images"), fields.get("audio")) {
        (Some(_), Some(_)) => return None,
        (None, Some(item)) => {
            let wav = inference_media::wav(item)?;
            limits::wav(&wav)?;
            (vec![wav], true)
        }
        (images, None) => {
            let images = inference_media::images(images)?;
            limits::images(&images)?;
            (images, false)
        }
    };
    Some(LocalGeneration {
        model: model.into(),
        prompt: prompt.into(),
        max_tokens: i32::try_from(tokens).ok()?,
        temperature: temperature as f32,
        media,
        audio,
    })
}

fn generate<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let bytes = req.body_prefix(MAX_BODY + 1).await?;
        if bytes.len() > MAX_BODY {
            let message = "Generation request exceeds 8 MiB";
            return Err(ApiError::new(413, "invalid-request", message)
                .public(message)
                .extra("reason", "request-too-large"));
        }
        let request = input(&bytes).ok_or_else(|| {
            let message = "Check the generation request fields and limits.";
            ApiError::new(400, "invalid-request", message).public(message)
        })?;
        Ok(Response::json(200, &engine(g)?.generate(request).await?))
    })
}
