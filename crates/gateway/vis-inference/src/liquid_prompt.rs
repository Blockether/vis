//! Rust rendering of `tokenizer.chat_template.systemone` from the D1 GGUFs.

use std::collections::BTreeSet;
use std::fmt::Write as _;

use serde_json::Value;
use vis_gateway_core::ports::{DecisionInput, DecisionQuestion, DecisionRefusal, QuestionKind};

// mtmd_default_marker() in the pinned llama.cpp build.
const MEDIA: &str = "<__media__>";
const STATE: &str = "<<d1omni:state>>";
const QUESTION: &str = "<<d1omni:question>>";
const OPTION: &str = "<<d1omni:option>>";

#[derive(Debug)]
pub(super) struct Prompt {
    pub parts: Vec<String>,
    pub labels: Vec<Vec<String>>,
    pub keys: Vec<String>,
}

pub(super) fn render(
    input: &DecisionInput,
    q: &DecisionQuestion,
    omni: bool,
) -> Result<Prompt, DecisionRefusal> {
    if q.instructions.is_null()
        || q.instructions.get("type").and_then(Value::as_str) == Some("input_audio")
        || (!input.files.is_empty() && (!omni || !input.images.is_empty() || input.files.len() > 1))
    {
        return Err(DecisionRefusal::InvalidRequest);
    }
    let (keys, descriptions): (Vec<_>, Vec<_>) = options(q, omni)?.into_iter().unzip();
    let (parts, labels) = if omni {
        (omni_parts(input, q, &keys, &descriptions), Vec::new())
    } else {
        let labels = label_groups(q.kind, &keys);
        let text = text_prompt(input, q, &keys, &descriptions, &labels)?;
        (text, labels)
    };
    if parts.iter().any(|part| part.contains('\0')) {
        return Err(DecisionRefusal::InvalidRequest);
    }
    Ok(Prompt {
        parts,
        labels,
        keys,
    })
}

fn choices(criteria: &Value) -> Result<Vec<(String, &Value)>, DecisionRefusal> {
    use DecisionRefusal::InvalidRequest;
    let mut seen = BTreeSet::new();
    let items: Vec<_> = if let Some(items) = criteria.as_array() {
        items
            .iter()
            .map(|item| {
                let key = item.as_str().ok_or(InvalidRequest)?;
                if !seen.insert(key) {
                    return Err(InvalidRequest);
                }
                Ok((key.to_owned(), &Value::Null))
            })
            .collect::<Result<_, _>>()?
    } else {
        criteria
            .as_object()
            .ok_or(InvalidRequest)?
            .iter()
            .map(|(key, value)| (key.clone(), value))
            .collect()
    };
    if !(1..=64).contains(&items.len()) {
        return Err(InvalidRequest);
    }
    Ok(items)
}
fn options(q: &DecisionQuestion, omni: bool) -> Result<Vec<(String, &Value)>, DecisionRefusal> {
    use DecisionRefusal::InvalidRequest;

    Ok(match q.kind {
        QuestionKind::Choice => choices(&q.criteria)?,
        QuestionKind::Score => {
            let levels = q.criteria.as_array().ok_or(InvalidRequest)?;
            if !(2..=10).contains(&levels.len()) {
                return Err(InvalidRequest);
            }
            levels
                .iter()
                .enumerate()
                .map(|(i, v)| (i.to_string(), v))
                .collect()
        }
        QuestionKind::Noul => {
            if !(q.criteria.is_null() || q.criteria.is_object()) {
                return Err(InvalidRequest);
            }
            let mut options = [("false", "no"), ("true", "yes")];
            // The 3B template trains yes first; Omni reads false first.
            if !omni {
                options.reverse();
            }
            options
                .into_iter()
                .map(|(key, alias)| {
                    let description = q
                        .criteria
                        .get(key)
                        .or_else(|| omni.then(|| q.criteria.get(alias)).flatten());
                    (key.into(), description.unwrap_or(&Value::Null))
                })
                .collect()
        }
    })
}

fn label_groups(kind: QuestionKind, keys: &[String]) -> Vec<Vec<String>> {
    let letters = keys
        .iter()
        .all(|key| key.len() == 1 && key.starts_with(|c: char| c.is_ascii_alphabetic()));
    keys.iter()
        .enumerate()
        .map(|(i, key)| match kind {
            QuestionKind::Choice if letters || keys.len() <= 26 => {
                let code = if letters {
                    key.clone()
                } else {
                    ('A'..='Z').nth(i).unwrap_or_default().to_string()
                };
                let spaced = format!(" {code}");
                vec![code, spaced]
            }
            // Unlike letters, the two-digit codes are not single tokens with a leading space.
            QuestionKind::Choice => vec![format!("{i:02}")],
            QuestionKind::Score => vec![key.clone()],
            // The 3B vocabulary includes NO but not YES.
            QuestionKind::Noul if key == "true" => vec!["yes".into(), "Yes".into()],
            QuestionKind::Noul => vec!["no".into(), "No".into(), "NO".into()],
        })
        .collect()
}

fn append_binary_options(text: &mut String, keys: &[String], descriptions: &[&Value]) {
    for (key, description) in keys.iter().zip(descriptions) {
        let label = if key == "true" { "Yes" } else { "No" };
        let item = if description.is_null() {
            "None".into()
        } else {
            payload(description, false)
        };
        write!(text, "\n{label}: {item}").ok();
    }
}
fn text_prompt(
    input: &DecisionInput,
    q: &DecisionQuestion,
    keys: &[String],
    descriptions: &[&Value],
    labels: &[Vec<String>],
) -> Result<Vec<String>, DecisionRefusal> {
    let mut text = String::from("<|startoftext|><|im_start|>user\n");
    text.push_str(&MEDIA.repeat(input.images.len()));
    let mut parts = Vec::new();
    if !input.state.is_null() {
        let state = match input.state.as_str() {
            Some(s) => s.into(),
            None => serde_json::to_string_pretty(&input.state)
                .map_err(|_| DecisionRefusal::InvalidRequest)?,
        };
        text.push_str(&state.replace(MEDIA, " "));
        // The newline-to-word boundary separates the shared state from the cached question.
        text.push_str("\n\n\n");
        parts.push(std::mem::take(&mut text));
        text.push_str("QUESTION:\n");
    }
    text.push_str(&payload(&q.instructions, false));
    match q.kind {
        QuestionKind::Choice => {
            text.push_str("\n\nOptions:");
            for ((key, description), label) in keys.iter().zip(descriptions).zip(labels) {
                let item = if truthy(description) {
                    payload(description, false)
                } else {
                    key.replace(MEDIA, " ").replace('_', " ")
                };
                write!(
                    text,
                    "\n{} {item}",
                    label.first().ok_or(DecisionRefusal::InvalidRequest)?
                )
                .ok();
            }
            text.push_str("\n\nReply with the option code only.");
        }
        QuestionKind::Noul => {
            if descriptions.iter().any(|d| !d.is_null()) {
                append_binary_options(&mut text, keys, descriptions);
            }
            text.push_str("\n\nReply with yes or no only.");
        }
        QuestionKind::Score => {
            text.push_str("\n\n");
            for (key, description) in keys.iter().zip(descriptions) {
                writeln!(text, "{key} {}", payload(description, false)).ok();
            }
            write!(
                text,
                "\nReply with a single digit 0-{} only.",
                keys.len().saturating_sub(1)
            )
            .ok();
        }
    }
    text.push_str("<|im_end|>\n<|im_start|>assistant\n");
    parts.push(text);
    Ok(parts)
}

fn omni_parts(
    input: &DecisionInput,
    q: &DecisionQuestion,
    keys: &[String],
    descriptions: &[&Value],
) -> Vec<String> {
    let audio = !input.files.is_empty();
    let state = if !input.state.is_null() {
        payload(&input.state, true)
    } else if audio {
        "{}".into()
    } else {
        String::new()
    };
    // Build the pieces at each template separator. The initial piece of media markers
    // is sent to C separately via the media argument, never as text.
    let mut parts = vec![
        "<|startoftext|><|reserved_7|>".into(),
        format!("{STATE}{state}"),
        format!("{QUESTION}<|reserved_8|>{}", payload(&q.instructions, true)),
    ];
    let criteria = descriptions.iter().any(|d| !d.is_null());
    for (i, (key, description)) in keys.iter().zip(descriptions).enumerate() {
        let key = escape(key, true);
        let item = (!description.is_null() && description.as_str() != Some(""))
            .then(|| payload(description, true));
        let yes = key == "true";
        let answer = if yes { "yes" } else { "no" };
        let option = match q.kind {
            QuestionKind::Choice if audio => format!("option_{i:03}: {}", item.unwrap_or(key)),
            QuestionKind::Choice => match item {
                Some(item) => format!("{key}: {item}"),
                None => key,
            },
            QuestionKind::Score => format!("level {key}: {}", payload(description, true)),
            QuestionKind::Noul if audio => format!("{key}: {answer}"),
            QuestionKind::Noul => {
                let item = item
                    .as_deref()
                    .unwrap_or(if !input.images.is_empty() && !criteria {
                        answer
                    } else if yes {
                        "yes, the statement holds"
                    } else {
                        "no, the statement does not hold"
                    });
                format!("{key}: {item}")
            }
        };
        parts.push("<|reserved_9|><|mask|>".into());
        parts.push(format!("{OPTION} {option}"));
        parts.push("<|reserved_10|>".into());
    }
    parts.push("<|reserved_11|>".into());
    parts
}

fn truthy(value: &Value) -> bool {
    match value {
        Value::Null => false,
        Value::Bool(v) => *v,
        Value::Number(v) => v.as_f64() != Some(0.0),
        Value::String(v) => !v.is_empty(),
        Value::Array(v) => !v.is_empty(),
        Value::Object(v) => !v.is_empty(),
    }
}

fn payload(value: &Value, omni: bool) -> String {
    if let Some(text) = value.as_str() {
        return escape(text, omni);
    }
    let mut json = String::new();
    write_json(&mut json, value);
    escape(&json, omni)
}

// Jinja's default tojson writes spaces after separators, but no indentation.
fn write_json(out: &mut String, value: &Value) {
    match value {
        Value::Array(items) => {
            out.push('[');
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    out.push_str(", ");
                }
                write_json(out, item);
            }
            out.push(']');
        }
        Value::Object(items) => {
            out.push('{');
            for (i, (key, item)) in items.iter().enumerate() {
                if i > 0 {
                    out.push_str(", ");
                }
                write!(out, "{}: ", Value::String(key.clone())).ok();
                write_json(out, item);
            }
            out.push('}');
        }
        Value::Null | Value::Bool(_) | Value::String(_) | Value::Number(_) => {
            write!(out, "{value}").ok();
        }
    }
}

fn escape(text: &str, omni: bool) -> String {
    let text = text.replace(MEDIA, " ");
    if !omni {
        return text;
    }
    let text = text.replace("<<d1omni:", "<<d1omni ");
    let mut escaped = String::new();
    let mut remaining = text.as_str();
    while let Some((before, rest)) = remaining.split_once("<|") {
        escaped.push_str(before);
        let len = rest
            .bytes()
            .take_while(|c| c.is_ascii_alphanumeric() || *c == b'_')
            .count();
        let (name, tail) = rest.split_at(len);
        if !name.is_empty()
            && let Some(after) = tail.strip_prefix("|>")
        {
            escaped.push_str("<¦");
            escaped.push_str(name);
            escaped.push_str("¦>");
            remaining = after;
        } else {
            escaped.push_str("<|");
            remaining = rest;
        }
    }
    escaped.push_str(remaining);
    escaped
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;

    fn empty_input() -> DecisionInput {
        DecisionInput {
            model: String::new(),
            state: Value::Null,
            images: Vec::new(),
            files: Vec::new(),
            questions: Vec::new(),
        }
    }

    fn question(kind: QuestionKind, criteria: Value) -> DecisionQuestion {
        DecisionQuestion {
            id: "q".into(),
            kind,
            instructions: json!("What?"),
            criteria,
        }
    }

    #[test]
    fn text_choice_renders_media_structured_state_and_labels_in_order() {
        let mut input = empty_input();
        input.state = json!({"animals": ["cat", "dog"]});
        input.images.push(b"\x89PNG\r\n\x1a\n".to_vec());
        let q = question(QuestionKind::Choice, json!(["dog_house", "cat"]));
        let prompt = render(&input, &q, false).unwrap();

        assert_eq!(prompt.keys, ["dog_house", "cat"]);
        assert_eq!(prompt.labels, [["A", " A"], ["B", " B"]]);
        assert_eq!(
            [prompt.parts.concat()],
            [concat!(
                "<|startoftext|><|im_start|>user\n<__media__>",
                "{\n  \"animals\": [\n    \"cat\",\n    \"dog\"\n  ]\n}",
                "\n\n\nQUESTION:\nWhat?\n\nOptions:\nA dog house\nB cat",
                "\n\nReply with the option code only.<|im_end|>\n<|im_start|>assistant\n",
            )]
        );
    }

    #[test]
    fn text_score_uses_only_digit_tokens() {
        let q = question(QuestionKind::Score, json!(["low", {"high": true}]));
        let prompt = render(&empty_input(), &q, false).unwrap();
        assert_eq!(prompt.keys, ["0", "1"]);
        assert_eq!(prompt.labels, [["0"], ["1"]]);
        assert_eq!(
            [prompt.parts.concat()],
            [concat!(
                "<|startoftext|><|im_start|>user\nWhat?\n\n0 low\n1 {\"high\": true}\n",
                "\nReply with a single digit 0-1 only.<|im_end|>\n<|im_start|>assistant\n",
            )]
        );
    }

    #[test]
    fn text_choice_uses_letters_or_two_digits() {
        let input = empty_input();
        let q = question(QuestionKind::Choice, json!(["z", "C"]));
        let prompt = render(&input, &q, false).unwrap();
        assert_eq!(prompt.labels, [["z", " z"], ["C", " C"]]);

        let q = question(
            QuestionKind::Choice,
            json!((0..27).map(|i| format!("item{i}")).collect::<Vec<_>>()),
        );
        let prompt = render(&input, &q, false).unwrap();
        assert_eq!(prompt.labels[0], ["00"]);
        assert_eq!(prompt.labels[26], ["26"]);
    }

    #[test]
    fn omni_audio_choice_uses_parts_without_media_markers() {
        let mut input = empty_input();
        input.files.push(b"RIFF\0\0\0\0WAVE".to_vec());
        let q = question(QuestionKind::Choice, json!({"bird": "calls", "fish": ""}));
        let prompt = render(&input, &q, true).unwrap();
        assert_eq!(prompt.keys, ["bird", "fish"]);
        assert!(prompt.labels.is_empty());
        assert_eq!(
            prompt.parts,
            [
                "<|startoftext|><|reserved_7|>",
                "<<d1omni:state>>{}",
                "<<d1omni:question>><|reserved_8|>What?",
                "<|reserved_9|><|mask|>",
                "<<d1omni:option>> option_000: calls",
                "<|reserved_10|>",
                "<|reserved_9|><|mask|>",
                "<<d1omni:option>> option_001: fish",
                "<|reserved_10|>",
                "<|reserved_11|>",
            ]
        );
    }

    #[test]
    fn noul_keys_follow_the_model_and_media_changes_omni_options() {
        let mut input = empty_input();
        let q = question(QuestionKind::Noul, Value::Null);
        let prompt = render(&input, &q, false).unwrap();
        assert_eq!(prompt.keys, ["true", "false"]);
        assert_eq!(prompt.labels[0], ["yes", "Yes"]);
        assert_eq!(prompt.labels[1], ["no", "No", "NO"]);

        let prompt = render(&input, &q, true).unwrap();
        assert_eq!(prompt.keys, ["false", "true"]);
        assert_eq!(
            prompt.parts[4],
            "<<d1omni:option>> false: no, the statement does not hold"
        );
        assert_eq!(
            prompt.parts[7],
            "<<d1omni:option>> true: yes, the statement holds"
        );

        input.images.push(b"\x89PNG\r\n\x1a\n".to_vec());
        let prompt = render(&input, &q, true).unwrap();
        assert_eq!(prompt.parts[4], "<<d1omni:option>> false: no");
        assert_eq!(prompt.parts[7], "<<d1omni:option>> true: yes");
    }

    #[test]
    fn omni_keeps_structured_payloads_but_escapes_prompt_control_text() {
        let mut input = empty_input();
        input.state = json!({"<|mask|>": ["<<d1omni:sep>>", "<__media__>"]});
        let q = question(QuestionKind::Score, json!(["low", "high"]));
        let prompt = render(&input, &q, true).unwrap();
        assert_eq!(
            prompt.parts[1],
            "<<d1omni:state>>{\"<¦mask¦>\": [\"<<d1omni sep>>\", \" \"]}"
        );
        assert_eq!(prompt.parts[4], "<<d1omni:option>> level 0: low");
        assert_eq!(prompt.parts[7], "<<d1omni:option>> level 1: high");
    }

    #[test]
    fn rejects_invalid_criteria_and_raw_nul() {
        let input = empty_input();
        let q = question(QuestionKind::Choice, json!(["duplicate", "duplicate"]));
        assert!(matches!(
            render(&input, &q, true),
            Err(DecisionRefusal::InvalidRequest)
        ));
        let mut q = question(QuestionKind::Noul, Value::Null);
        q.instructions = json!("a\0b");
        assert!(matches!(
            render(&input, &q, false),
            Err(DecisionRefusal::InvalidRequest)
        ));
    }
}
