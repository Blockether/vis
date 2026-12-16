//! Local decision scores. Model selection applies to one call, not the session.

use super::gateway::request;
use crate::{CallContext, Error, Result, base64};
use serde::Serialize;
use serde_json::{Value, json};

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

    fn body(self) -> Result<Value> {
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
        let mut body = json!({"model":model,"state":self.state});
        if !self.images.is_empty() {
            body["images"] = Value::Array(self.images.into_iter().map(Value::String).collect());
        }
        if let Some(audio) = self.audio {
            body["files"] = json!([audio]);
        }
        match self.task {
            DecisionTask::Intent => body["task"] = json!("intent"),
            DecisionTask::Relevance => body["task"] = json!("relevance"),
            DecisionTask::Interruption => body["task"] = json!("interruption"),
            DecisionTask::Completion => body["task"] = json!("completion"),
            DecisionTask::Routing(names) => {
                body["task"] = json!("routing");
                body["criteria"] = json!(names);
            }
            DecisionTask::ToolSelection(names) => {
                body["task"] = json!("tool_selection");
                body["criteria"] = json!(names);
            }
            DecisionTask::Questions(questions) => body["questions"] = questions,
        }
        Ok(body)
    }
}

impl CallContext {
    /// Return decision scores, routing and token usage from the local gateway.
    pub async fn infer(&self, input: Infer) -> Result<Value> {
        request(
            self,
            "POST",
            "/v1/systemone".into(),
            None,
            Some(input.body()?),
        )
        .await
    }

    /// List local decision models and their installation and load state.
    pub async fn decision_models(&self) -> Result<Value> {
        request(self, "GET", "/v1/decisions/models".into(), None, None).await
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
