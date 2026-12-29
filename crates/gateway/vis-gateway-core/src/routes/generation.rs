//! Text generation with installed local models.
mod limits;

use super::{
    common::answer,
    inference_media::{self, MAX_BODY},
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    ports::{Inference, LocalGeneration},
    services::ApiFuture,
};
use serde::Deserialize;
use serde_json::Value;
use std::borrow::Cow;
use vis_contract::foreign;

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
    Box::pin(async move { answer(200, engine(g)?.generation_models().await?) })
}

/// The body of a request. Images and audio that are there must be media, so null is refused.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Body<'a> {
    #[serde(borrow)]
    model: Cow<'a, str>,
    #[serde(borrow)]
    prompt: Cow<'a, str>,
    #[serde(default = "output_limit")]
    max_tokens: u64,
    #[serde(default)]
    temperature: f64,
    #[serde(default, deserialize_with = "foreign::given")]
    images: Option<Value>,
    #[serde(default, deserialize_with = "foreign::given")]
    audio: Option<Value>,
}

const fn output_limit() -> u64 {
    256
}

fn input(bytes: &[u8]) -> Option<LocalGeneration> {
    let Body {
        model,
        prompt,
        max_tokens,
        temperature,
        images,
        audio,
    } = serde_json::from_slice(bytes).ok()?;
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
    if !(1..=2048).contains(&max_tokens) || !(0.0..=2.0).contains(&temperature) {
        return None;
    }
    let (media, audio) = match (images.as_ref(), audio.as_ref()) {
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
        max_tokens: i32::try_from(max_tokens).ok()?,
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
                .detail(|error| error.reason = Some("request-too-large".into())));
        }
        let request = input(&bytes).ok_or_else(|| {
            let message = "Check the generation request fields and limits.";
            ApiError::new(400, "invalid-request", message).public(message)
        })?;
        answer(200, engine(g)?.generate(request).await?)
    })
}
