//! Local decision catalog and typed inference.

use super::{
    common::path_id,
    decisions_catalog::{DEFAULT_MODEL, OMNI, PINNED},
};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    ports::{
        DecisionInput, DecisionQuestion, DecisionRefusal as Refusal, LocalDecision, Precision,
        QuestionKind, Residency, ResidencyState,
    },
    services::ApiFuture,
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/decisions/models", models),
    (Method::Get, "/v1/decisions/models/:model-ref", model),
    (Method::Post, "/v1/decisions/models/:model-ref/load", load),
    (Method::Post, "/v1/systemone", decide),
];

const MAX_IMAGES: usize = 4;
const MAX_INFER_BODY: usize = 8 * 1024 * 1024;

async fn residency(g: &Gateway, model: &str) -> Result<Residency, ApiError> {
    match g.services().inference.as_deref() {
        Some(local) => {
            local
                .decision_residency(model.into(), Precision::Int8)
                .await
        }
        None => Ok(Residency::default()),
    }
}

async fn local_row(g: &Gateway, name: &str, revision: &str) -> Result<Value, ApiError> {
    let Residency { installed, state } = residency(g, name).await?;
    let state = match state {
        ResidencyState::Cold => "cold",
        ResidencyState::Loading => "loading",
        ResidencyState::Ready => "ready",
    };
    let mut row = json!({
        "model_ref": name,
        "revision": revision,
        "installed": installed,
        "residency": state,
        "variants": {"int8": {"installed": installed, "residency": state}},
    });
    if name == DEFAULT_MODEL {
        row["projector_installed"] = json!(
            g.services()
                .inference
                .as_deref()
                .is_some_and(|local| local.d3_projector_installed())
        );
    } else {
        row["license"] = json!("LFM Open License");
        row["license_url"] = json!(format!(
            "https://huggingface.co/LiquidAI/{name}-GGUF/blob/{revision}/LICENSE"
        ));
        row["notice"] = json!(
            "Read the LFM Open License before downloading. Commercial terms include a USD 10 million annual revenue threshold."
        );
    }
    Ok(row)
}

fn models<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let mut rows = Vec::new();
        for (name, revision) in PINNED {
            rows.push(local_row(g, name, revision).await?);
        }
        Ok(Response::json(200, &json!({"models": rows})))
    })
}

fn model<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let name = path_id(p, "model-ref");
        let (name, revision) = PINNED
            .iter()
            .find(|row| row.0 == name)
            .ok_or(Refusal::UnknownModel)?;
        Ok(Response::json(200, &local_row(g, name, revision).await?))
    })
}

fn load<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let name = path_id(p, "model-ref");
        let (name, revision) = PINNED
            .iter()
            .find(|row| row.0 == name)
            .ok_or(Refusal::UnknownModel)?;
        let bytes = req.body_prefix(1025).await?;
        let accepted = if bytes.is_empty() {
            false
        } else {
            #[derive(serde::Deserialize)]
            #[serde(deny_unknown_fields)]
            struct Load {
                #[serde(default)]
                accept_license: bool,
            }
            if bytes.len() > 1024 {
                return Err(Refusal::InvalidRequest.into());
            }
            serde_json::from_slice::<Load>(&bytes)
                .map_err(|_| Refusal::InvalidRequest)?
                .accept_license
        };
        if *name != DEFAULT_MODEL && !accepted && !residency(g, name).await?.installed {
            return Err(Refusal::LicenseRequired.into());
        }
        let local = g.services().inference.as_deref().ok_or_else(|| {
            Refusal::Unavailable("Decision model runtime is not available".into())
        })?;
        local.load_decision((*name).into(), accepted).await?;
        Ok(Response::json(200, &local_row(g, name, revision).await?))
    })
}

fn media(
    value: Option<&Value>,
    max_items: usize,
    valid: fn(&str, &[u8]) -> bool,
) -> Result<Vec<Vec<u8>>, Refusal> {
    let Some(value) = value else {
        return Ok(Vec::new());
    };
    value
        .as_array()
        .filter(|items| items.len() <= max_items)
        .ok_or(Refusal::InvalidRequest)?
        .iter()
        .map(|item| {
            let uri = item.as_str().ok_or(Refusal::InvalidRequest)?;
            let (header, payload) = uri.split_once(',').ok_or(Refusal::InvalidRequest)?;
            let mime = header
                .strip_prefix("data:")
                .and_then(|header| header.strip_suffix(";base64"))
                .ok_or(Refusal::InvalidRequest)?;
            if !payload.len().is_multiple_of(4) {
                return Err(Refusal::InvalidRequest);
            }
            let bytes = vis_codec::base64::base64_decode(payload).ok_or(Refusal::InvalidRequest)?;
            if !valid(mime, &bytes) {
                return Err(Refusal::InvalidRequest);
            }
            Ok(bytes)
        })
        .collect()
}

fn preset(task: &Value, options: Option<&Value>) -> Result<DecisionQuestion, Refusal> {
    let id = task.as_str().ok_or(Refusal::InvalidRequest)?;
    let (kind, instructions, criteria) = match id {
        "intent" => (
            QuestionKind::Choice,
            "Classify the primary intent of the user's message.",
            json!(["question", "action request", "feedback", "other"]),
        ),
        "routing" => (
            QuestionKind::Choice,
            "Choose the best destination for the request from the listed destinations.",
            choice_options(options)?,
        ),
        "tool_selection" => (
            QuestionKind::Choice,
            "Choose the best tool for the request from the listed tools.",
            choice_options(options)?,
        ),
        "relevance" => (
            QuestionKind::Score,
            "Rate how well the supplied content addresses the query in the state.",
            json!([
                "not relevant",
                "slightly relevant",
                "partly relevant",
                "mostly relevant",
                "directly relevant"
            ]),
        ),
        "interruption" => (
            QuestionKind::Noul,
            "Does the new input warrant interrupting the current work?",
            Value::Null,
        ),
        "completion" => (
            QuestionKind::Noul,
            "Does the result satisfy the task requirements stated in the input?",
            Value::Null,
        ),
        _ => return Err(Refusal::InvalidRequest),
    };
    if options.is_some() && !matches!(id, "routing" | "tool_selection") {
        return Err(Refusal::InvalidRequest);
    }
    Ok(DecisionQuestion {
        id: id.into(),
        kind,
        instructions: json!(instructions),
        criteria,
    })
}

fn choice_options(options: Option<&Value>) -> Result<Value, Refusal> {
    let options = options.ok_or(Refusal::InvalidRequest)?;
    if options
        .as_array()
        .is_some_and(|items| (1..=64).contains(&items.len()) && items.iter().all(non_blank))
    {
        Ok(options.clone())
    } else {
        Err(Refusal::InvalidRequest)
    }
}

fn non_blank(value: &Value) -> bool {
    value.as_str().is_some_and(|text| !text.trim().is_empty())
}

fn text(value: &Value) -> String {
    value
        .as_str()
        .map_or_else(|| value.to_string(), str::to_owned)
}

fn input(model: String, request: &Value) -> Result<DecisionInput, Refusal> {
    let state = request.get("state").ok_or(Refusal::InvalidRequest)?;
    if !(state.is_null() || state.is_string() || state.is_array() || state.is_object()) {
        return Err(Refusal::InvalidRequest);
    }
    let state_text = text(state);
    if state_text.encode_utf16().count() > 65536 {
        return Err(Refusal::InvalidRequest);
    }
    let questions = match (
        request.get("task"),
        request.get("questions"),
        request.get("criteria"),
    ) {
        (Some(task), None, criteria) => vec![preset(task, criteria)?],
        (None, Some(questions), None) => custom_questions(questions)?,
        _ => return Err(Refusal::InvalidRequest),
    };
    if model == DEFAULT_MODEL
        && (request
            .get("images")
            .and_then(Value::as_array)
            .is_some_and(Vec::is_empty)
            || request.get("files").is_some())
    {
        return Err(Refusal::InvalidRequest);
    }
    let images = media(
        request.get("images"),
        MAX_IMAGES,
        |mime, bytes| match mime {
            "image/jpeg" => bytes.starts_with(b"\xff\xd8\xff"),
            "image/png" => bytes.starts_with(b"\x89PNG\r\n\x1a\n"),
            _ => false,
        },
    )?;
    let files = media(request.get("files"), 1, |mime, bytes| {
        mime == "audio/wav"
            && bytes.starts_with(b"RIFF")
            && bytes.get(8..).is_some_and(|tail| tail.starts_with(b"WAVE"))
    })?;
    if (!files.is_empty() && (model != OMNI || !images.is_empty()))
        || (state.is_null() && images.is_empty() && files.is_empty())
    {
        return Err(Refusal::InvalidRequest);
    }
    Ok(DecisionInput {
        model,
        state: state.clone(),
        images,
        files,
        questions,
    })
}

fn custom_questions(questions: &Value) -> Result<Vec<DecisionQuestion>, Refusal> {
    questions
        .as_object()
        .filter(|q| q.len() <= 16)
        .ok_or(Refusal::InvalidRequest)?
        .iter()
        .map(|(id, q)| {
            if id.trim().is_empty() || !q.is_object() || q["instructions"].is_null() {
                return Err(Refusal::InvalidRequest);
            }
            let instructions = text(&q["instructions"]);
            if instructions.encode_utf16().count() > 4096 {
                return Err(Refusal::InvalidRequest);
            }
            let criteria = &q["criteria"];
            let bound = |items: &[Value]| (1..=64).contains(&items.len());
            let kind = match q["type"].as_str() {
                Some("choice")
                    if criteria
                        .as_array()
                        .is_some_and(|v| bound(v) && v.iter().all(non_blank))
                        || criteria.as_object().is_some_and(|v| {
                            (1..=64).contains(&v.len())
                                && v.iter().all(|(label, description)| {
                                    !label.trim().is_empty() && non_blank(description)
                                })
                        }) =>
                {
                    QuestionKind::Choice
                }
                Some("score")
                    if criteria.as_array().is_some_and(|v| {
                        (2..=10).contains(&v.len()) && v.iter().all(non_blank)
                    }) =>
                {
                    QuestionKind::Score
                }
                Some("noul")
                    if criteria.is_null()
                        || criteria.as_object().is_some_and(|v| {
                            v.len() == 2
                                && ["true", "false"]
                                    .iter()
                                    .all(|&key| v.get(key).is_some_and(non_blank))
                        }) =>
                {
                    QuestionKind::Noul
                }
                _ => return Err(Refusal::InvalidRequest),
            };
            Ok(DecisionQuestion {
                id: id.into(),
                kind,
                instructions: q["instructions"].clone(),
                criteria: criteria.clone(),
            })
        })
        .collect()
}

fn decide<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let bytes = req.body_prefix(MAX_INFER_BODY + 1).await?;
        if bytes.len() > MAX_INFER_BODY {
            let message = "Decision request exceeds 8 MiB";
            return Err(ApiError::new(413, "invalid-request", message)
                .public(message)
                .extra("reason", "request-too-large"));
        }
        let body: Value = serde_json::from_slice(&bytes).map_err(|_| Refusal::InvalidRequest)?;
        let fields = body.as_object().ok_or(Refusal::InvalidRequest)?;
        if fields.keys().any(|key| {
            !matches!(
                key.as_str(),
                "model"
                    | "precision"
                    | "state"
                    | "questions"
                    | "task"
                    | "criteria"
                    | "images"
                    | "files"
            )
        }) || fields.get("precision").is_some_and(|value| value != "int8")
        {
            return Err(Refusal::InvalidRequest.into());
        }
        let name = match body.get("model") {
            None => DEFAULT_MODEL,
            Some(value) => value.as_str().ok_or(Refusal::InvalidRequest)?,
        };
        let (name, revision) = PINNED
            .iter()
            .find(|row| row.0 == name)
            .ok_or(Refusal::UnknownModel)?;
        let input = input((*name).into(), &body)?;
        if !residency(g, name).await?.installed {
            if *name == DEFAULT_MODEL && !input.images.is_empty() {
                return Err(Refusal::ProjectorNotInstalled.into());
            }
            return Err(Refusal::ModelNotInstalled.into());
        }
        let answer = if input.questions.is_empty() {
            json!({
                "model": name,
                "routing": {"model": name, "model_ref": name, "revision": revision, "precision": "int8"},
                "answers": {}, "usage": {"input_tokens": 0, "output_tokens": 0},
            })
        } else {
            let local = g
                .services()
                .inference
                .as_deref()
                .ok_or(Refusal::ModelNotInstalled)?;
            local
                .decide(LocalDecision {
                    input,
                    model_ref: (*name).into(),
                    model_id: (*name).into(),
                    revision: Some((*revision).into()),
                    precision: Precision::Int8,
                })
                .await?
        };
        Ok(Response::json(200, &answer))
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decision_media_arrives_as_bytes_in_request_order() {
        let request = json!({
            "state": null,
            "task": "completion",
            "images": ["data:image/png;base64,iVBORw0KGgo=", "data:image/jpeg;base64,/9j/"]
        });
        let images = input(OMNI.into(), &request).unwrap().images;
        assert_eq!(
            input(DEFAULT_MODEL.into(), &request).unwrap().images,
            images
        );
        assert_eq!(
            images,
            vec![b"\x89PNG\r\n\x1a\n".to_vec(), b"\xff\xd8\xff".to_vec()]
        );

        let request = json!({
            "state": null,
            "task": "completion",
            "files": ["data:audio/wav;base64,UklGRgAAAABXQVZF"]
        });
        let files = input(OMNI.into(), &request).unwrap().files;
        assert_eq!(files, vec![b"RIFF\0\0\0\0WAVE".to_vec()]);
    }

    #[test]
    fn decision_media_rejects_bad_syntax_and_mismatched_magic() {
        for uri in [
            "image/png;base64,iVBORw0KGgo=",
            "data:image/png,iVBORw0KGgo=",
            "data:image/png;base64,iVBORw0KGgo",
            "data:image/png;base64,iVBORw0KGgo===",
            "data:image/png;base64,iVBORw0KGg =",
            "data:image/jpeg;base64,iVBORw0KGgo=",
            "data:image/png;base64,UklGRgAAAABXQVZF",
            "data:audio/wav;base64,UklGRgAAAABXQVZF",
        ] {
            let request = json!({"state": null, "task": "completion", "images": [uri]});
            assert_eq!(
                input(OMNI.into(), &request).unwrap_err(),
                Refusal::InvalidRequest,
                "{uri}"
            );
        }
    }
}
