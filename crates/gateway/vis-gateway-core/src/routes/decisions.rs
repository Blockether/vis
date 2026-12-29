//! Local decision catalog and typed inference.

use super::{
    common::{answer, path_id},
    decisions_catalog::{DEFAULT_MODEL, OMNI, PINNED},
    inference_media::{self, MAX_BODY as MAX_INFER_BODY},
};
use crate::{
    ApiError, Gateway, Method, Param, Params, Request, Response,
    ports::{
        DecisionInput, DecisionQuestion, DecisionRefusal as Refusal, LocalDecision, Precision,
        QuestionKind, Residency,
    },
    services::ApiFuture,
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{
    decisions::{DecisionModel, DecisionModelVariants, DecisionModelVariantsInt8, DecisionModels},
    foreign,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/decisions/models", models),
    (Method::Get, "/v1/decisions/models/:model-ref", model),
    (Method::Post, "/v1/decisions/models/:model-ref/load", load),
    (Method::Post, "/v1/systemone", decide),
];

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

async fn local_row(g: &Gateway, name: &str, revision: &str) -> Result<DecisionModel, ApiError> {
    let Residency { installed, state } = residency(g, name).await?;
    let int8 = DecisionModelVariantsInt8 {
        installed,
        residency: state,
    };
    let variants = DecisionModelVariants { int8 };
    let mut row = DecisionModel::new(name.into(), revision.into(), installed, state, variants);
    if name == DEFAULT_MODEL {
        let local = g.services().inference.as_deref();
        row.projector_installed = Some(local.is_some_and(|local| local.d3_projector_installed()));
    } else {
        row.license = Some("LFM Open License".into());
        row.license_url = Some(format!(
            "https://huggingface.co/LiquidAI/{name}-GGUF/blob/{revision}/LICENSE"
        ));
        row.notice = Some(
            "Read the LFM Open License before downloading. Commercial terms include a USD 10 million annual revenue threshold."
                .into(),
        );
    }
    Ok(row)
}

fn models<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let mut models = Vec::new();
        for (name, revision) in PINNED {
            models.push(local_row(g, name, revision).await?);
        }
        answer(200, DecisionModels { models })
    })
}

fn model<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let name = path_id(p, Param::ModelRef);
        let (name, revision) = PINNED
            .iter()
            .find(|row| row.0 == name)
            .ok_or(Refusal::UnknownModel)?;
        answer(200, local_row(g, name, revision).await?)
    })
}

fn load<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let name = path_id(p, Param::ModelRef);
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
        answer(200, local_row(g, name, revision).await?)
    })
}

/// A question that a request names in place of its own ones.
#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
enum Preset {
    Intent,
    Routing,
    ToolSelection,
    Relevance,
    Interruption,
    Completion,
}

fn preset(task: Preset, options: Option<&Value>) -> Result<DecisionQuestion, Refusal> {
    if options.is_some() && !matches!(task, Preset::Routing | Preset::ToolSelection) {
        return Err(Refusal::InvalidRequest);
    }
    let (id, kind, instructions, criteria) = match task {
        Preset::Intent => (
            "intent",
            QuestionKind::Choice,
            "Classify the primary intent of the user's message.",
            json!(["question", "action request", "feedback", "other"]),
        ),
        Preset::Routing => (
            "routing",
            QuestionKind::Choice,
            "Choose the best destination for the request from the listed destinations.",
            choice_options(options)?,
        ),
        Preset::ToolSelection => (
            "tool_selection",
            QuestionKind::Choice,
            "Choose the best tool for the request from the listed tools.",
            choice_options(options)?,
        ),
        Preset::Relevance => (
            "relevance",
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
        Preset::Interruption => (
            "interruption",
            QuestionKind::Noul,
            "Does the new input warrant interrupting the current work?",
            Value::Null,
        ),
        Preset::Completion => (
            "completion",
            QuestionKind::Noul,
            "Does the result satisfy the task requirements stated in the input?",
            Value::Null,
        ),
    };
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

/// The body of a request. A field that is there must be right, so null is no absent field.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Body {
    #[serde(default = "default_model")]
    model: String,
    #[serde(default = "default_precision")]
    precision: Precision,
    #[serde(default, deserialize_with = "foreign::given")]
    state: Option<Value>,
    #[serde(default, deserialize_with = "foreign::given")]
    questions: Option<Value>,
    #[serde(default, deserialize_with = "foreign::given")]
    task: Option<Preset>,
    #[serde(default, deserialize_with = "foreign::given")]
    criteria: Option<Value>,
    #[serde(default, deserialize_with = "foreign::given")]
    images: Option<Value>,
    #[serde(default, deserialize_with = "foreign::given")]
    files: Option<Value>,
}

fn default_model() -> String {
    DEFAULT_MODEL.into()
}

const fn default_precision() -> Precision {
    Precision::Int8
}

fn input(request: Body) -> Result<DecisionInput, Refusal> {
    let Body { model, state, .. } = request;
    let state = state.ok_or(Refusal::InvalidRequest)?;
    if !(state.is_null() || state.is_string() || state.is_array() || state.is_object()) {
        return Err(Refusal::InvalidRequest);
    }
    let state_text = text(&state);
    if state_text.encode_utf16().count() > 65536 {
        return Err(Refusal::InvalidRequest);
    }
    let questions = match (request.task, &request.questions, &request.criteria) {
        (Some(task), None, criteria) => vec![preset(task, criteria.as_ref())?],
        (None, Some(questions), None) => custom_questions(questions)?,
        _ => return Err(Refusal::InvalidRequest),
    };
    if model == DEFAULT_MODEL
        && (request
            .images
            .as_ref()
            .and_then(Value::as_array)
            .is_some_and(Vec::is_empty)
            || request.files.is_some())
    {
        return Err(Refusal::InvalidRequest);
    }
    let images = inference_media::images(request.images.as_ref()).ok_or(Refusal::InvalidRequest)?;
    let files = match request.files {
        None => Vec::new(),
        Some(value) => value
            .as_array()
            .filter(|items| items.len() <= 1)
            .ok_or(Refusal::InvalidRequest)?
            .iter()
            .map(|file| inference_media::wav(file).ok_or(Refusal::InvalidRequest))
            .collect::<Result<Vec<_>, _>>()?,
    };
    if (!files.is_empty() && (model != OMNI || !images.is_empty()))
        || (state.is_null() && images.is_empty() && files.is_empty())
    {
        return Err(Refusal::InvalidRequest);
    }
    Ok(DecisionInput {
        model,
        state,
        images,
        files,
        questions,
    })
}

/// A question of a request. A model reads instructions and criteria of each JSON type.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Question<'a> {
    #[serde(borrow, rename = "type", deserialize_with = "foreign::word")]
    kind: Option<Cow<'a, str>>,
    instructions: Value,
    criteria: Value,
}

fn custom_questions(questions: &Value) -> Result<Vec<DecisionQuestion>, Refusal> {
    questions
        .as_object()
        .filter(|q| q.len() <= 16)
        .ok_or(Refusal::InvalidRequest)?
        .iter()
        .map(|(id, q)| {
            let Question {
                kind,
                instructions,
                criteria,
            } = foreign::view(q);
            if id.trim().is_empty() || instructions.is_null() {
                return Err(Refusal::InvalidRequest);
            }
            if text(&instructions).encode_utf16().count() > 4096 {
                return Err(Refusal::InvalidRequest);
            }
            let bound = |items: &[Value]| (1..=64).contains(&items.len());
            let kind = match kind.as_deref() {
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
                instructions,
                criteria,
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
                .detail(|error| error.reason = Some("request-too-large".into())));
        }
        let body: Body = serde_json::from_slice(&bytes).map_err(|_| Refusal::InvalidRequest)?;
        let precision = body.precision;
        let (name, revision) = PINNED
            .iter()
            .find(|row| row.0 == body.model)
            .ok_or(Refusal::UnknownModel)?;
        let input = input(body)?;
        if !residency(g, name).await?.installed {
            if *name == DEFAULT_MODEL && !input.images.is_empty() {
                return Err(Refusal::ProjectorNotInstalled.into());
            }
            return Err(Refusal::ModelNotInstalled.into());
        }
        let work = LocalDecision {
            input,
            model_ref: (*name).into(),
            model_id: (*name).into(),
            revision: Some((*revision).into()),
            precision,
        };
        if work.input.questions.is_empty() {
            return answer(200, work.answer(BTreeMap::new(), 0));
        }
        let local = g.services().inference.as_deref();
        let local = local.ok_or(Refusal::ModelNotInstalled)?;
        answer(200, local.decide(work).await?)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn asked(model: &str, request: &Value) -> Result<DecisionInput, Refusal> {
        let mut body: Body = serde_json::from_value(request.clone()).unwrap();
        body.model = model.into();
        input(body)
    }

    #[test]
    fn decision_media_arrives_as_bytes_in_request_order() {
        let request = json!({
            "state": null,
            "task": "completion",
            "images": ["data:image/png;base64,iVBORw0KGgo=", "data:image/jpeg;base64,/9j/"]
        });
        let images = asked(OMNI, &request).unwrap().images;
        assert_eq!(asked(DEFAULT_MODEL, &request).unwrap().images, images);
        assert_eq!(
            images,
            vec![b"\x89PNG\r\n\x1a\n".to_vec(), b"\xff\xd8\xff".to_vec()]
        );

        let request = json!({
            "state": null,
            "task": "completion",
            "files": ["data:audio/wav;base64,UklGRgAAAABXQVZF"]
        });
        let files = asked(OMNI, &request).unwrap().files;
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
                asked(OMNI, &request).unwrap_err(),
                Refusal::InvalidRequest,
                "{uri}"
            );
        }
    }
}
