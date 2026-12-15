//! Decision catalog, registry, training and typed inference.

use super::{common::path_id, decisions_catalog::PINNED};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    contract_data::DECISION_UPLOAD_MAX,
    ports::{
        DecisionInput, DecisionQuestion, DecisionRefusal as Refusal, DecisionUpload, LocalDecision,
        Precision, QuestionKind, Residency, ResidencyState,
    },
    services::ApiFuture,
};
use serde_json::{Value, json};
use std::cell::Cell;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/decisions/models", models),
    (Method::Post, "/v1/decisions/models", import),
    (Method::Get, "/v1/decisions/models/:model-ref", model),
    (Method::Get, "/v1/decisions/aliases/:alias", alias),
    (Method::Put, "/v1/decisions/aliases/:alias", alias),
    (Method::Post, "/v1/decisions/training/jobs", training),
    (
        Method::Get,
        "/v1/decisions/training/jobs/:job-id",
        training_job,
    ),
    (
        Method::Delete,
        "/v1/decisions/training/jobs/:job-id",
        training_job,
    ),
    (Method::Post, "/v1/systemone", decide),
];

const REMOTE_PREFIX: &str = "openai/";
const REMOTE_MODEL: &str = "openai/gpt-6-luna";
const MAX_INFER_BODY: usize = 128 * 1024;
const MAX_REGISTRY_BODY: usize = 8 * 1024;
const TRAINING_INPUTS: &[&str] = &[
    "train_data",
    "eval_data",
    "training_config",
    "validation_policy",
];

fn public(status: u16, kind: &'static str, text: &'static str) -> ApiError {
    ApiError::new(status, kind, text).public(text)
}

fn pinned(name: &str) -> Option<(&'static str, bool)> {
    PINNED
        .iter()
        .find(|row| row.0 == name)
        .map(|row| (row.1, row.2))
}

async fn residency(g: &Gateway, model: &str, precision: Precision) -> Result<Residency, ApiError> {
    match g.services().inference.as_deref() {
        Some(local) => local.decision_residency(model.into(), precision).await,
        None => Ok(Residency::default()),
    }
}

fn state(residency: Residency) -> Value {
    let state = match residency.state {
        ResidencyState::Cold => "cold",
        ResidencyState::Loading => "loading",
        ResidencyState::Ready => "ready",
    };
    json!({"installed": residency.installed, "residency": state})
}

async fn local_row(g: &Gateway, name: &str, revision: &str, int8: bool) -> Result<Value, ApiError> {
    let mut row = state(residency(g, name, Precision::Fp32).await?);
    row["model_ref"] = json!(name);
    row["revision"] = json!(revision);
    if int8 {
        row["variants"] = json!({"int8": state(residency(g, name, Precision::Int8).await?)});
    }
    Ok(row)
}

async fn catalog(g: &Gateway) -> Result<Vec<Value>, ApiError> {
    let mut rows = Vec::new();
    for (name, revision, int8) in PINNED {
        rows.push(local_row(g, name, revision, *int8).await?);
    }
    if let Some(registry) = g.services().decision_registry.as_deref() {
        let mut versions = registry.versions().await?;
        versions.sort_by(|a, b| a.model_ref.cmp(&b.model_ref));
        for model in versions {
            rows.push(local_row(g, &model.model_ref, &model.revision, false).await?);
        }
    }
    let available = if let Some(remote) = g.services().decision_provider.as_deref() {
        remote.available().await.unwrap_or(false)
    } else {
        false
    };
    rows.push(json!({"model_ref": REMOTE_MODEL, "provider": "openai", "residency": "remote", "available": available}));
    Ok(rows)
}

fn models<'a>(g: &'a Gateway, _: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move { Ok(Response::json(200, &json!({"models": catalog(g).await?}))) })
}

fn model<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let name = path_id(p, "model-ref");
        let row = catalog(g)
            .await?
            .into_iter()
            .find(|r| r["model_ref"] == name)
            .ok_or_else(|| public(404, "unknown-model", "Decision model is not registered"))?;
        Ok(Response::json(200, &row))
    })
}

fn hex(value: &str, size: usize) -> bool {
    value.len() == size
        && value
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn immutable(value: &str) -> bool {
    value
        .strip_prefix("sha256-")
        .is_some_and(|sha| hex(sha, 64))
}

fn alias_name(value: &str) -> bool {
    value.len() <= 64
        && value.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        && value
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
        && pinned(value).is_none()
}

struct UploadSlot<'a>(&'a Cell<bool>);
impl Drop for UploadSlot<'_> {
    fn drop(&mut self) {
        self.0.set(false);
    }
}

fn import<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sha = req
            .headers
            .get("x-content-sha256")
            .filter(|sha| hex(sha, 64))
            .ok_or_else(|| {
                public(
                    400,
                    "invalid-request",
                    "A SHA-256 upload digest is required",
                )
            })?;
        let declared = req
            .headers
            .get("content-length")
            .map(|value| {
                value
                    .parse::<i64>()
                    .ok()
                    .filter(|n| *n >= 0)
                    .map(|n| n as u64)
                    .ok_or_else(|| public(400, "invalid-request", "Invalid upload length"))
            })
            .transpose()?;
        if declared.is_some_and(|n| n > DECISION_UPLOAD_MAX) {
            return Err(public(
                413,
                "upload-too-large",
                "Decision archive exceeds the upload limit",
            ));
        }
        if g.decision_upload.replace(true) {
            return Err(public(
                503,
                "capacity-exceeded",
                "Another decision upload is in progress",
            ));
        }
        let _slot = UploadSlot(&g.decision_upload);
        let (mut upload, verified) =
            DecisionUpload::new(req.take_body_chunks().await?, declared, sha.into());
        let unavailable = || Refusal::Unavailable("Decision model runtime is not available".into());
        if let Some(registry) = g.services().decision_registry.as_deref() {
            let row = registry
                .import(upload, g.services().inference.clone())
                .await?;
            if !verified.get() {
                return Err(Refusal::InvalidArchive.into());
            }
            if g.services().inference.is_none() {
                return Err(unavailable().into());
            }
            Ok(Response::json(201, &row))
        } else {
            while upload.read().await?.is_some() {}
            Err(unavailable().into())
        }
    })
}

fn parse(bytes: &[u8]) -> Result<Value, Refusal> {
    vis_codec::wire::parse_json(&String::from_utf8_lossy(bytes))
        .filter(Value::is_object)
        .ok_or(Refusal::InvalidRequest)
}

fn alias<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let name = path_id(p, "alias");
        let registry = g.services().decision_registry.as_deref();
        if req.method == "GET" {
            let row = if let Some(registry) = registry.filter(|_| alias_name(&name)) {
                registry.alias(name).await?
            } else {
                None
            };
            return Ok(Response::json(
                200,
                &row.ok_or_else(|| public(404, "unknown-model", "Decision alias does not exist"))?,
            ));
        }
        let bytes = req.body_prefix(MAX_REGISTRY_BODY + 1).await?;
        if !req.has_body() || bytes.len() > MAX_REGISTRY_BODY {
            return Err(public(
                413,
                "invalid-request",
                "Decision alias request exceeds 8 KiB",
            ));
        }
        let body = parse(&bytes)?;
        let target = body["model_ref"].as_str().ok_or(Refusal::InvalidRequest)?;
        if !body
            .as_object()
            .ok_or(Refusal::InvalidRequest)?
            .keys()
            .all(|k| matches!(k.as_str(), "model_ref" | "expected_current"))
        {
            return Err(Refusal::InvalidRequest.into());
        }
        let expected = body["expected_current"].as_str();
        if !alias_name(&name)
            || !immutable(target)
            || !(body["expected_current"].is_null() || expected.is_some_and(immutable))
        {
            return Err(Refusal::InvalidAlias.into());
        }
        let row = match registry {
            Some(registry) => {
                registry
                    .activate(name, target.into(), expected.map(str::to_owned))
                    .await?
            }
            None => None,
        };
        Ok(Response::json(200, &row.ok_or(Refusal::UnknownModel)?))
    })
}

fn training<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !req.has_body() {
            return Err(public(
                400,
                "invalid-request",
                "A decision training request is required",
            ));
        }
        let bytes = req.body_prefix(MAX_REGISTRY_BODY + 1).await?;
        if bytes.len() > MAX_REGISTRY_BODY {
            return Err(public(
                413,
                "invalid-request",
                "Decision training request exceeds 8 KiB",
            ));
        }
        let body = parse(&bytes)?;
        let fields = body.as_object().ok_or(Refusal::InvalidRequest)?;
        let model = fields
            .get("model_id")
            .map_or(Some("laya-typed-decisions"), Value::as_str);
        if !TRAINING_INPUTS.iter().all(|k| fields.contains_key(*k))
            || !fields.keys().all(|k| {
                TRAINING_INPUTS.contains(&k.as_str())
                    || matches!(k.as_str(), "source_job_id" | "model_id")
            })
            || !model.is_some_and(|m| pinned(m).is_some())
        {
            return Err(Refusal::InvalidRequest.into());
        }
        // The training host checks configuration before it resolves approved inputs.
        let job = match g.services().decision_registry.as_deref() {
            Some(registry) => registry.training_start(body).await?,
            None => None,
        }
        .ok_or(Refusal::TrainingUnavailable)?;
        Ok(Response::json(202, &job))
    })
}

fn training_job<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "job-id");
        let job = match g.services().decision_registry.as_deref() {
            Some(registry)
                if super::common::valid_uuid(&id)
                    && !id.bytes().any(|b| b.is_ascii_uppercase()) =>
            {
                registry.training_job(id, req.method == "DELETE").await?
            }
            _ => None,
        }
        .ok_or_else(|| public(404, "unknown-job", "Decision training job does not exist"))?;
        Ok(Response::json(
            if job["status"] == "cancelling" {
                202
            } else {
                200
            },
            &job,
        ))
    })
}

// Keep source object order and the separator spacing of Python's json.dumps.
fn write_python(out: &mut String, value: &Value) {
    match value {
        Value::Array(values) => {
            out.push('[');
            for (i, v) in values.iter().enumerate() {
                if i > 0 {
                    out.push_str(", ");
                }
                write_python(out, v);
            }
            out.push(']');
        }
        Value::Object(fields) => {
            out.push('{');
            for (i, (k, v)) in fields.iter().enumerate() {
                if i > 0 {
                    out.push_str(", ");
                }
                out.push_str(&json!(k).to_string());
                out.push_str(": ");
                write_python(out, v);
            }
            out.push('}');
        }
        _ => out.push_str(&value.to_string()),
    }
}

fn text(value: &Value) -> String {
    if let Some(s) = value.as_str() {
        return s.into();
    }
    let mut out = String::new();
    write_python(&mut out, value);
    out
}

fn input(model: String, request: &Value) -> Result<DecisionInput, Refusal> {
    let state = &request["state"];
    if !(state.is_string() || state.is_array() || state.is_object()) {
        return Err(Refusal::InvalidRequest);
    }
    let state_text = text(state);
    let questions = request["questions"]
        .as_object()
        .filter(|q| q.len() <= 16)
        .ok_or(Refusal::InvalidRequest)?;
    if state_text.encode_utf16().count() > 65536 {
        return Err(Refusal::InvalidRequest);
    }
    let questions = questions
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
                        .is_some_and(|v| bound(v) && v.iter().all(Value::is_string))
                        || criteria
                            .as_object()
                            .is_some_and(|v| (1..=64).contains(&v.len())) =>
                {
                    QuestionKind::Choice
                }
                Some("score") if criteria.as_array().is_some_and(|v| bound(v)) => {
                    QuestionKind::Score
                }
                Some("noul") if criteria.is_null() || criteria.is_object() => QuestionKind::Noul,
                _ => return Err(Refusal::InvalidRequest),
            };
            Ok(DecisionQuestion {
                id: id.into(),
                kind,
                instructions,
                raw_instructions: q["instructions"].clone(),
                criteria: criteria.clone(),
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(DecisionInput {
        model,
        state: state.clone(),
        state_text,
        questions,
    })
}

fn empty_answer(engine: &str, routing: Value) -> Value {
    json!({"model": engine, "routing": routing, "answers": {}, "usage": {"input_tokens": 0, "output_tokens": 0}})
}

async fn local_decision(
    g: &Gateway,
    model: &str,
    requested: Option<Precision>,
    body: &Value,
) -> Result<Value, ApiError> {
    let registry = g.services().decision_registry.as_deref();
    let (model_id, model_ref, revision, precision) = if let Some((revision, int8)) = pinned(model) {
        let precision = if let Some(precision) = requested {
            precision
        } else if let Some(registry) = registry {
            // The configured default is checked even when the pinned row only has FP32.
            let configured = registry.precision().await?;
            if int8 { configured } else { Precision::Fp32 }
        } else {
            Precision::Fp32
        };
        if precision == Precision::Int8 && !int8 {
            return Err(Refusal::UnknownArtifact.into());
        }
        (model.into(), model.into(), revision.into(), precision)
    } else {
        let imported = match registry {
            Some(registry) => registry.resolve(model.into()).await?,
            None => None,
        }
        .ok_or(Refusal::UnknownModel)?;
        if requested == Some(Precision::Int8) {
            return Err(Refusal::InvalidRequest.into());
        }
        (
            imported.model_id,
            imported.model_ref,
            imported.revision,
            Precision::Fp32,
        )
    };
    let local = g
        .services()
        .inference
        .as_deref()
        .ok_or(Refusal::ModelNotInstalled)?;
    if !local
        .decision_residency(model_ref.clone(), precision)
        .await?
        .installed
    {
        return Err(Refusal::ModelNotInstalled.into());
    }
    let input = input(model.into(), body)?;
    if input.questions.is_empty() {
        let mut routing = json!({"model": model, "model_ref": model_ref, "revision": revision});
        if precision == Precision::Int8 {
            routing["precision"] = json!("int8");
        }
        let engine = if model_id == "laya-typed-decisions" {
            "laya-rl-agent"
        } else {
            &model_id
        };
        return Ok(empty_answer(engine, routing));
    }
    Ok(local
        .decide(LocalDecision {
            input,
            model_ref,
            model_id,
            revision: Some(revision),
            precision,
        })
        .await?)
}

fn decide<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let bytes = req.body_prefix(MAX_INFER_BODY + 1).await?;
        if !req.has_body() || bytes.len() > MAX_INFER_BODY {
            return Err(
                public(413, "invalid-request", "Decision request exceeds 128 KiB")
                    .extra("reason", "request-too-large"),
            );
        }
        let body = parse(&bytes)?;
        let precision = match body.get("precision") {
            None => None,
            Some(v) if v == "fp32" => Some(Precision::Fp32),
            Some(v) if v == "int8" => Some(Precision::Int8),
            _ => return Err(Refusal::InvalidRequest.into()),
        };
        let name = body["model"]
            .as_str()
            .filter(|name| !name.trim().is_empty())
            .ok_or(Refusal::ModelRequired)?;
        let answer = match name.strip_prefix(REMOTE_PREFIX).filter(|id| !id.is_empty()) {
            Some(id) => {
                if precision.is_some() {
                    return Err(Refusal::InvalidRequest.into());
                }
                let request = input(name.into(), &body)?;
                if request.questions.is_empty() {
                    empty_answer(
                        id,
                        json!({"model": name, "model_ref": name, "provider": "openai"}),
                    )
                } else {
                    let provider = g
                        .services()
                        .decision_provider
                        .as_deref()
                        .ok_or(Refusal::ProviderUnavailable)?;
                    provider.decide(request).await?
                }
            }
            None => local_decision(g, name, precision, &body).await?,
        };
        Ok(Response::json(200, &answer))
    })
}
