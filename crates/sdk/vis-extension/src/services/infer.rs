//! Local decision scores. Model selection applies to one call, not the session.

use super::gateway::request;
use crate::{CallContext, Error, Result, base64, encode_result};
use serde::Serialize;
use serde_json::Value;
use vis_contract::decisions::DecisionModels;
pub use vis_contract::decisions::{
    DecisionAnswer, DecisionModel as InstalledDecisionModel, DecisionResult, DecisionRouting,
    DecisionUsage,
};

#[derive(Clone, Copy, Debug, Serialize)]
pub enum DecisionModel {
    #[serde(rename = "d3-edge")]
    D3Edge,
    #[serde(rename = "d1-omni-600M")]
    D1Omni600M,
    #[serde(rename = "d1-3B")]
    D1ThreeB,
}

/// Pick one preset or supply a System One questions object.
#[derive(Clone, Debug)]
pub enum DecisionTask {
    Intent,
    Routing(Vec<String>),
    ToolSelection(Vec<String>),
    Relevance,
    Interruption,
    Completion,
    Questions(Value),
}

/// The body of `POST /v1/systemone`: a preset task, or questions of its own.
#[derive(Serialize)]
struct DecisionBody {
    model: DecisionModel,
    state: Value,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    images: Vec<String>,
    /// At most one recording.
    #[serde(skip_serializing_if = "Option::is_none")]
    files: Option<[String; 1]>,
    #[serde(skip_serializing_if = "Option::is_none")]
    criteria: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    questions: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    task: Option<Preset>,
}

/// A task that the gateway knows by name.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Preset {
    Intent,
    Relevance,
    Interruption,
    Completion,
    Routing,
    ToolSelection,
}

/// Defaults to D3 Edge for text or JSON and D1 Omni for media.
#[derive(Clone, Debug)]
pub struct Infer {
    model: Option<DecisionModel>,
    state: Value,
    task: DecisionTask,
    images: Vec<String>,
    audio: Option<String>,
}

impl Infer {
    /// For media alone, pass `Value::Null` as the state.
    #[must_use]
    pub fn new(state: impl Into<Value>, task: DecisionTask) -> Self {
        Self {
            model: None,
            state: state.into(),
            task,
            images: Vec::new(),
            audio: None,
        }
    }

    /// Use an installed model. This never downloads weights.
    #[must_use]
    pub fn model(mut self, model: DecisionModel) -> Self {
        self.model = Some(model);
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

    /// Set the WAV recording for D1 Omni, without images.
    #[must_use]
    pub fn wav(mut self, bytes: &[u8]) -> Self {
        self.audio = Some(format!("data:audio/wav;base64,{}", base64::encode(bytes)));
        self
    }

    fn body(self) -> Result<DecisionBody> {
        let model = self
            .model
            .unwrap_or(if self.images.is_empty() && self.audio.is_none() {
                DecisionModel::D3Edge
            } else {
                DecisionModel::D1Omni600M
            });
        if self.images.len() > 4
            || (self.audio.is_some()
                && (!self.images.is_empty() || !matches!(model, DecisionModel::D1Omni600M)))
        {
            return Err(Error::BadArguments);
        }
        let mut body = DecisionBody {
            model,
            state: self.state,
            images: self.images,
            files: self.audio.map(|audio| [audio]),
            criteria: None,
            questions: None,
            task: None,
        };
        match self.task {
            DecisionTask::Intent => body.task = Some(Preset::Intent),
            DecisionTask::Relevance => body.task = Some(Preset::Relevance),
            DecisionTask::Interruption => body.task = Some(Preset::Interruption),
            DecisionTask::Completion => body.task = Some(Preset::Completion),
            DecisionTask::Routing(names) => {
                body.criteria = Some(names);
                body.task = Some(Preset::Routing);
            }
            DecisionTask::ToolSelection(names) => {
                body.criteria = Some(names);
                body.task = Some(Preset::ToolSelection);
            }
            DecisionTask::Questions(questions) => body.questions = Some(questions),
        }
        Ok(body)
    }
}

impl CallContext {
    /// Return decision scores, routing and token usage from the local gateway.
    pub async fn infer(&self, input: Infer) -> Result<DecisionAnswer> {
        let reply = request(
            self,
            "POST",
            "/v1/systemone".into(),
            None,
            Some(encode_result(input.body()?)?),
        )
        .await?;
        serde_json::from_value(reply).map_err(|_| Error::InvalidResult)
    }

    /// List local decision models and their installation and load state.
    pub async fn decision_models(&self) -> Result<Vec<InstalledDecisionModel>> {
        let reply = request(self, "GET", "/v1/decisions/models".into(), None, None).await?;
        let DecisionModels { models } =
            serde_json::from_value(reply).map_err(|_| Error::InvalidResult)?;
        Ok(models)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_incompatible_media_before_calling_the_gateway() {
        let input = Infer::new(Value::Null, DecisionTask::Intent);
        assert!(input.clone().wav(b"wav").png(b"image").body().is_err());
        assert!(
            input
                .clone()
                .model(DecisionModel::D3Edge)
                .wav(b"wav")
                .body()
                .is_err()
        );
        assert!(
            (0..5)
                .fold(input, |request, _| request.jpeg(b"image"))
                .body()
                .is_err()
        );
    }
}
