//! Decision model input before the engine call and answers after it.

pub(crate) mod gliner;

use serde_json::{Value, json};
use tokenizers::Tokenizer;
use vis_gateway_core::ports::{
    DecisionQuestion, DecisionRefusal as Error, LocalDecision, Precision, QuestionKind,
};

#[derive(Debug)]
pub(crate) struct Encoder {
    tokenizer: Tokenizer,
    config: Value,
    special: [i64; 4],
    max: usize,
    head: usize,
}

/// One row of the graph input, before the engine pads the batch.
#[derive(Debug)]
pub(crate) struct Row {
    pub(crate) ids: Vec<i64>,
    pub(crate) markers: Vec<i64>,
    pub(crate) kind: i64,
}

#[derive(Debug)]
pub(crate) struct Prepared {
    work: LocalDecision,
    options: Vec<Vec<(String, String)>>,
    input_tokens: usize,
}

impl Encoder {
    pub(crate) fn new(config: &[u8], tokenizer: &[u8]) -> Result<Self, Error> {
        let config: Value = serde_json::from_slice(config).map_err(|_| Error::InvalidBundle)?;
        let max = config["max_len"]
            .as_u64()
            .filter(|n| (128..=2048).contains(n))
            .ok_or(Error::InvalidBundle)? as usize;
        let head = config["head_max_len"]
            .as_u64()
            .filter(|n| (64..=512).contains(n))
            .ok_or(Error::InvalidBundle)? as usize;
        let mut tokenizer = Tokenizer::from_bytes(tokenizer).map_err(|_| Error::InvalidBundle)?;
        tokenizer.with_padding(None);
        tokenizer
            .with_truncation(None)
            .map_err(|_| Error::InvalidBundle)?;
        let mut special = [0; 4];
        for (index, label) in ["[PAD]", "[CLS]", "[SEP]", "[MASK]"]
            .into_iter()
            .enumerate()
        {
            special[index] = i64::from(tokenizer.token_to_id(label).ok_or(Error::InvalidBundle)?);
        }
        Ok(Self {
            tokenizer,
            config,
            special,
            max,
            head,
        })
    }

    pub(crate) fn pad_id(&self) -> i64 {
        self.special[0]
    }

    fn encode(&self, text: &str) -> Result<Vec<i64>, Error> {
        self.tokenizer
            .encode(text.replace("[MASK]", " "), false)
            .map(|row| row.get_ids().iter().map(|&id| i64::from(id)).collect())
            .map_err(|_| Error::InvalidBundle)
    }

    fn row(
        &self,
        state: &[i64],
        question: &DecisionQuestion,
        options: &[(String, String)],
    ) -> Result<Row, Error> {
        let [_, cls, sep, mask] = self.special;
        let (kind, code) = kind(question.kind);
        let mut options = options
            .iter()
            .map(|(_, text)| {
                self.encode(&format!(" {text}")).map(|ids| {
                    std::iter::once(mask)
                        .chain(ids.into_iter().take(48))
                        .collect::<Vec<_>>()
                })
            })
            .collect::<Result<Vec<_>, _>>()?;
        let budget =
            |options: &[Vec<i64>]| self.head.saturating_sub(options.iter().map(Vec::len).sum());
        if budget(&options) < 16 {
            let per = ((self.head - 16) / options.len()).max(4);
            for option in &mut options {
                option.truncate(per);
            }
        }
        let instruction = self.encode(&format!("{kind} question: {}", question.instructions))?;
        let mut ids = vec![cls];
        ids.extend(instruction.into_iter().take(budget(&options).max(8)));
        ids.push(sep);
        let mut markers = Vec::new();
        for option in options {
            if ids.len() >= self.max {
                return Err(Error::InvalidRequest);
            }
            markers.push(ids.len() as i64);
            ids.extend(option);
        }
        ids.push(sep);
        ids.extend(
            state
                .iter()
                .take(self.max.saturating_sub(ids.len() + 1))
                .copied(),
        );
        ids.push(sep);
        ids.truncate(self.max);
        Ok(Row {
            ids,
            markers,
            kind: code as i64,
        })
    }

    pub(crate) fn prepare(&self, work: LocalDecision) -> Result<(Prepared, Vec<Row>), Error> {
        let state = self.encode(&work.input.state_text)?;
        let mut options = Vec::new();
        let mut rows = Vec::new();
        for question in &work.input.questions {
            let choices = choices(question);
            if choices.is_empty() {
                return Err(Error::InvalidRequest);
            }
            rows.push(self.row(&state, question, &choices)?);
            options.push(choices);
        }
        let input_tokens = rows.iter().map(|r| r.ids.len()).sum();
        Ok((
            Prepared {
                work,
                options,
                input_tokens,
            },
            rows,
        ))
    }

    pub(crate) fn finish(
        &self,
        prepared: Prepared,
        heads: impl ExactSizeIterator<Item = (Vec<f32>, Vec<f32>)>,
    ) -> Result<Value, Error> {
        let Prepared {
            work,
            options,
            input_tokens,
        } = prepared;
        if heads.len() != options.len() {
            return Err(Error::InvalidBundle);
        }
        let mut answers = serde_json::Map::new();
        for ((q, choices), (logits, actions)) in work.input.questions.iter().zip(options).zip(heads)
        {
            answers.insert(
                q.id.clone(),
                answer(&self.config, q, &choices, &logits, &actions)?,
            );
        }
        let mut routing =
            json!({"model":work.input.model,"model_ref":work.model_ref,"revision":work.revision});
        if work.precision == Precision::Int8 {
            routing["precision"] = json!("int8");
        }
        Ok(
            json!({"model":"laya-rl-agent", "routing":routing, "answers":answers,
            "usage":{"input_tokens":input_tokens, "output_tokens":0}}),
        )
    }
}

pub(crate) fn kind(kind: QuestionKind) -> (&'static str, usize) {
    match kind {
        QuestionKind::Choice => ("choice", 0),
        QuestionKind::Score => ("score", 1),
        QuestionKind::Noul => ("noul", 2),
    }
}

fn text(value: &Value) -> String {
    value
        .as_str()
        .map_or_else(|| value.to_string(), str::to_owned)
}

pub(crate) fn choices(question: &DecisionQuestion) -> Vec<(String, String)> {
    let criteria = &question.criteria;
    match question.kind {
        QuestionKind::Choice => {
            if let Some(items) = criteria.as_object() {
                items
                    .iter()
                    .map(|(label, desc)| {
                        (
                            label.clone(),
                            if desc.is_null() || desc == "" {
                                label.clone()
                            } else {
                                format!("{label}: {}", text(desc))
                            },
                        )
                    })
                    .collect()
            } else {
                criteria
                    .as_array()
                    .into_iter()
                    .flatten()
                    .filter_map(Value::as_str)
                    .map(|id| (id.into(), id.into()))
                    .collect()
            }
        }
        QuestionKind::Score => criteria
            .as_array()
            .into_iter()
            .flatten()
            .enumerate()
            .map(|(i, value)| (i.to_string(), format!("level {i}: {}", text(value))))
            .collect(),
        QuestionKind::Noul => [
            ("false", "no, the statement does not hold"),
            ("true", "yes, the statement holds"),
        ]
        .into_iter()
        .map(|(id, fallback)| {
            let desc = &criteria[id];
            let desc = if desc.is_null() || desc == "" {
                fallback.into()
            } else {
                text(desc)
            };
            (id.into(), format!("{id}: {desc}"))
        })
        .collect(),
    }
}

fn softmax(values: &[f32], temperature: f64) -> Result<Vec<f64>, Error> {
    if values.is_empty() || values.iter().any(|value| !value.is_finite()) {
        return Err(Error::InvalidBundle);
    }
    let peak = values.iter().copied().fold(f32::NEG_INFINITY, f32::max);
    let mut weights = values
        .iter()
        .map(|&value| ((f64::from(value) - f64::from(peak)) / temperature).exp())
        .collect::<Vec<_>>();
    let total = weights.iter().sum::<f64>();
    for weight in &mut weights {
        *weight /= total;
    }
    Ok(weights)
}

fn round(value: f64) -> f64 {
    (value * 10_000.0).round() / 10_000.0
}

pub(crate) fn answer(
    config: &Value,
    question: &DecisionQuestion,
    choices: &[(String, String)],
    logits: &[f32],
    actions: &[f32],
) -> Result<Value, Error> {
    let (kind, code) = kind(question.kind);
    let n = choices.len();
    let bucket = match n {
        0..=2 => "2",
        3..=5 => "3-5",
        6..=10 => "6-10",
        _ => "11+",
    };
    let temp = config["temperature_by_options"][format!("{kind}:{bucket}")]
        .as_f64()
        .or(config["temperature"][code].as_f64())
        .unwrap_or(1.0)
        .clamp(0.5, 5.0);
    let scores = softmax(logits.get(..n).ok_or(Error::InvalidBundle)?, temp)?;
    let actions = softmax(actions, 1.0)?;
    let action = json!({"act_probability":round(actions[0])});
    let entropy = -scores.iter().map(|s| s * s.max(1.0e-12).ln()).sum::<f64>();
    let confidence = if n < 2 {
        1.0
    } else {
        round((1.0 - entropy / (n as f64).ln()).clamp(0.0, 1.0))
    };
    let probabilities: serde_json::Map<_, _> = choices
        .iter()
        .zip(&scores)
        .map(|((id, _), &score)| (id.clone(), json!(round(score))))
        .collect();
    let row = match question.kind {
        QuestionKind::Choice => {
            let index = (1..n).fold(0, |best, i| if scores[i] > scores[best] { i } else { best });
            json!({"type":kind, "choice":choices[index].0, "probabilities":probabilities, "confidence":confidence, "action":action})
        }
        QuestionKind::Score => {
            let score = scores
                .iter()
                .enumerate()
                .map(|(i, prob)| i as f64 * prob)
                .sum::<f64>();
            let legend: serde_json::Map<_, _> = question
                .criteria
                .as_array()
                .into_iter()
                .flatten()
                .enumerate()
                .map(|(i, v)| (i.to_string(), v.clone()))
                .collect();
            json!({"type":kind, "score":round(score), "legend":legend, "probabilities":probabilities, "confidence":confidence, "action":action})
        }
        QuestionKind::Noul => {
            json!({"type":kind, "noul":round(scores[1]), "confidence":round(scores[1].max(1.0-scores[1])), "action":action})
        }
    };
    Ok(row)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::ports::DecisionInput;

    #[test]
    fn forms_one_row_and_reads_the_matching_heads() {
        let tokenizer = json!({
            "model": {"type":"WordLevel", "vocab":{
                "[PAD]":0,"[CLS]":1,"[SEP]":2,"[MASK]":3,"[UNK]":4,
                "blue sky":5,"choice question: Weather?":6," sunny":7," rainy":8
            },"unk_token":"[UNK]"}
        });
        let encoder = Encoder::new(
            br#"{"max_len":128,"head_max_len":64}"#,
            &serde_json::to_vec(&tokenizer).unwrap(),
        )
        .unwrap();
        let (prepared, rows) = encoder
            .prepare(LocalDecision {
                input: DecisionInput {
                    model: "laya-typed-decisions".into(),
                    state: json!("blue sky"),
                    state_text: "blue sky".into(),
                    questions: vec![DecisionQuestion {
                        id: "weather".into(),
                        kind: QuestionKind::Choice,
                        instructions: "Weather?".into(),
                        raw_instructions: json!("Weather?"),
                        criteria: json!(["sunny", "rainy"]),
                    }],
                },
                model_ref: "laya-typed-decisions".into(),
                model_id: "laya-typed-decisions".into(),
                revision: Some("fixture".into()),
                precision: Precision::Int8,
            })
            .unwrap();
        assert_eq!(encoder.pad_id(), 0);
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].ids, [1, 6, 2, 3, 7, 3, 8, 2, 5, 2]);
        assert_eq!(rows[0].markers, [3, 5]);
        assert_eq!(rows[0].kind, 0);
        let reply = encoder
            .finish(prepared, [(vec![2.0, 0.0], vec![0.0, 0.0])].into_iter())
            .unwrap();
        assert_eq!(reply["answers"]["weather"]["choice"], "sunny");
        assert_eq!(
            reply["answers"]["weather"]["probabilities"]["sunny"],
            0.8808
        );
        assert_eq!(
            reply["answers"]["weather"]["action"]["act_probability"],
            0.5
        );
        assert_eq!(reply["routing"]["precision"], "int8");
        assert_eq!(reply["usage"]["input_tokens"], 10);
    }
}
