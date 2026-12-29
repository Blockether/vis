//! A decision question and its answer, for the native models D1 and D3.
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::decisions::{DecisionAnswer, DecisionResult};
use vis_gateway_core::ports::{DecisionRefusal, LocalDecision, QuestionKind};
use vis_inference_c::decision::{Kind, Prediction};

/// How sure a model is of a choice or a score: from the probabilities and the best label.
pub(crate) type Confidence = fn(QuestionKind, &[f64], usize) -> Result<f64, DecisionRefusal>;

pub(crate) const fn native(kind: QuestionKind) -> Kind {
    match kind {
        QuestionKind::Choice => Kind::Choice,
        QuestionKind::Score => Kind::Score,
        QuestionKind::Noul => Kind::Noul,
    }
}

pub(crate) fn index(i: usize) -> Result<f64, DecisionRefusal> {
    u16::try_from(i)
        .map(f64::from)
        .map_err(|_| DecisionRefusal::InvalidRequest)
}

/// Put the answer of each question under its id. `labels` are those of each question, in order.
pub(crate) fn reply(
    work: &LocalDecision,
    labels: impl Iterator<Item = Vec<String>>,
    predictions: &[Prediction],
    confidence: Confidence,
) -> Result<DecisionAnswer, DecisionRefusal> {
    let mut answers = BTreeMap::new();
    let mut tokens = 0_u64;
    let asked = work.input.questions.iter().zip(labels);
    for ((q, keys), prediction) in asked.zip(predictions) {
        tokens = tokens.saturating_add(prediction.tokens);
        let result = answer(
            q.kind,
            &q.criteria,
            &keys,
            &prediction.logits,
            prediction.temperature,
            confidence,
        )?;
        if answers.insert(q.id.clone(), result).is_some() {
            return Err(DecisionRefusal::InvalidRequest);
        }
    }
    Ok(work.answer(answers, tokens))
}

pub(crate) fn answer(
    kind: QuestionKind,
    criteria: &Value,
    keys: &[String],
    logits: &[f32],
    temperature: f32,
    confidence: Confidence,
) -> Result<DecisionResult, DecisionRefusal> {
    let (best, &peak) = logits
        .iter()
        .enumerate()
        .rev()
        .max_by(|a, b| a.1.total_cmp(b.1))
        .ok_or(DecisionRefusal::InvalidRequest)?;
    let max = f64::from(peak);
    let mut probs = logits
        .iter()
        .map(|&v| ((f64::from(v) - max) / f64::from(temperature)).exp())
        .collect::<Vec<_>>();
    let total = probs.iter().sum::<f64>();
    for p in &mut probs {
        *p /= total;
    }
    let probabilities: BTreeMap<_, _> = keys.iter().cloned().zip(probs.iter().copied()).collect();
    Ok(match kind {
        QuestionKind::Noul => {
            let mut rows = keys.iter().zip(&probs);
            let yes = rows.find(|(key, _)| *key == "true");
            let (_, &noul) = yes.ok_or(DecisionRefusal::InvalidRequest)?;
            DecisionResult::Noul {
                noul,
                confidence: noul.max(1. - noul),
            }
        }
        QuestionKind::Choice => DecisionResult::Choice {
            choice: keys
                .get(best)
                .cloned()
                .ok_or(DecisionRefusal::InvalidRequest)?,
            probabilities,
            confidence: confidence(kind, &probs, best)?,
        },
        QuestionKind::Score => {
            let mut score = 0.;
            let mut legend = BTreeMap::new();
            for (i, (p, key)) in probs.iter().zip(keys).enumerate() {
                score += index(i)? * p;
                let text = criteria
                    .get(i)
                    .and_then(Value::as_str)
                    .ok_or(DecisionRefusal::InvalidRequest)?;
                legend.insert(key.clone(), text.to_owned());
            }
            DecisionResult::Score {
                score,
                legend,
                probabilities,
                confidence: confidence(kind, &probs, best)?,
            }
        }
    })
}
