//! In-process D3 Edge decisions.
use crate::{
    edge_prompt::render,
    question::{self, index},
};
use std::path::Path;
use vis_contract::{decisions::DecisionAnswer, env::Var};
use vis_gateway_core::ports::{DecisionRefusal, LocalDecision, QuestionKind};
use vis_inference_c::d3::{self, Model, Question};
fn refusal(error: d3::Error) -> DecisionRefusal {
    match error {
        d3::Error::Library => {
            DecisionRefusal::Unavailable("D3 needs libllama 1.1.1 in VIS_D3_LIB_DIR".into())
        }
        d3::Error::VisionLibrary => DecisionRefusal::Unavailable(
            "D3 images need libmtmd from the same llama.cpp build as libllama in VIS_D3_LIB_DIR"
                .into(),
        ),
        d3::Error::Model => DecisionRefusal::InvalidBundle,
        d3::Error::Invalid => DecisionRefusal::InvalidRequest,
        d3::Error::TooLong(input_tokens) => DecisionRefusal::InputTooLong {
            input_tokens,
            max_input_tokens: 16384,
        },
        d3::Error::Inference => DecisionRefusal::Unavailable("D3 evaluation failed".into()),
    }
}
pub(crate) struct Runner {
    model: Model,
}
impl Runner {
    pub(crate) fn open(dir: &Path) -> Result<Self, DecisionRefusal> {
        let model = dir.join("model.gguf");
        if !model.is_file() {
            return Err(DecisionRefusal::ModelNotInstalled);
        }
        let model =
            Model::open(&crate::llama::library_dir(Var::D3LibDir)?, &model).map_err(refusal)?;
        Ok(Self { model })
    }
    pub(crate) fn predict(
        &mut self,
        work: &LocalDecision,
        images: &[Vec<u8>],
        projector: Option<&Path>,
    ) -> Result<DecisionAnswer, DecisionRefusal> {
        if let Some(projector) = projector {
            self.model.open_projector(projector).map_err(refusal)?;
        }
        let items = &work.input.questions;
        let prompts = items
            .iter()
            .map(|q| render(&work.input, q))
            .collect::<Result<Vec<_>, _>>()?;
        let questions = items
            .iter()
            .zip(&prompts)
            .map(|(q, prompt)| Question {
                kind: question::native(q.kind),
                parts: &prompt.parts,
                count: prompt.keys.len(),
            })
            .collect::<Vec<_>>();
        let predictions = self
            .model
            .eval_with_images(&questions, images)
            .map_err(refusal)?;
        let labels = prompts.into_iter().map(|prompt| prompt.keys);
        question::reply(work, labels, &predictions, confidence)
    }
}
pub(crate) fn images(work: &LocalDecision) -> Result<&[Vec<u8>], DecisionRefusal> {
    let input = &work.input;
    if input.images.len() > 4
        || !input.files.is_empty()
        || input
            .images
            .iter()
            .any(|bytes| !crate::liquid::valid_media(bytes, true))
        || crate::liquid::embedded_media(&input.state)
    {
        return Err(DecisionRefusal::InvalidRequest);
    }
    Ok(&input.images)
}

/// D3 reports one minus normalized entropy for categorical and ordinal answers.
fn confidence(_: QuestionKind, probs: &[f64], _: usize) -> Result<f64, DecisionRefusal> {
    let n = index(probs.len())?;
    if n <= 1. {
        return Ok(1.);
    }
    let entropy = -probs
        .iter()
        .filter(|&&p| p > 0.)
        .map(|p| p * p.ln())
        .sum::<f64>();
    Ok((1. - entropy / n.ln()).clamp(0., 1.))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::question::answer;
    use serde_json::{Value, json};

    #[test]
    fn entropy_confidence_tracks_ambiguity() {
        let keys = ["x".into(), "y".into()];
        let logits = [0., 3.0_f32.ln()];
        let kind = QuestionKind::Choice;
        let r = answer(kind, &Value::Null, &keys, &logits, 1., confidence).unwrap();
        let r = json!(r);
        assert_eq!(r["choice"], "y");
        assert!((r["confidence"].as_f64().unwrap() - 0.188722).abs() < 0.00001);
    }
    #[test]
    fn calibrated_answers() {
        let keys = ["false".into(), "true".into()];
        let logits = [1000., 1000.];
        let scale = json!(["low", "high"]);
        let get = |kind| json!(answer(kind, &scale, &keys, &logits, 1., confidence).unwrap());
        assert_eq!(get(QuestionKind::Noul)["noul"], 0.5);
        assert_eq!(get(QuestionKind::Choice)["confidence"], 0.0);
        assert_eq!(get(QuestionKind::Score)["score"], 0.5);
    }
}
