//! Convert an operator value to the type of its input field.

use crate::views::node::{Kind, Node};
use serde::Deserialize;
use serde_json::{Value, json};
use std::collections::BTreeSet;

/// One input of a form.
pub(super) struct Field {
    pub(super) id: String,
    pub(super) is_secret: bool,
    pub(super) default: Option<Value>,
    is_required: bool,
    form: Form,
}

enum Form {
    Checkbox,
    Choice(Choice),
    Range(Range),
    Datetime(Datetime),
    Otp(Length),
    Text { is_multiline: bool, length: Length },
}

struct Choice {
    allowed: Vec<String>,
    is_multiple: bool,
    /// A select refuses an option that comes twice.
    is_select: bool,
}

struct Range {
    min: f64,
    max: f64,
    is_whole: bool,
}

struct Datetime {
    mode: Mode,
    min: Option<String>,
    max: Option<String>,
}

#[derive(Clone, Copy, Default, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Mode {
    #[default]
    Date,
    Time,
    Datetime,
}

#[derive(Clone, Copy)]
struct Length {
    min: Option<u64>,
    max: Option<u64>,
}

/// The keys of an input node that say which values fit. The node passed its contract check.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Keys {
    options: Vec<Choosable>,
    is_multiple: bool,
    mode: Mode,
    /// A number, or the text of a date.
    min: Option<Value>,
    max: Option<Value>,
    step: Option<Value>,
    min_length: Option<u64>,
    max_length: Option<u64>,
}

#[derive(Deserialize)]
struct Choosable {
    value: String,
}

impl Keys {
    fn range(&self) -> Range {
        let number = |value: &Option<Value>| value.as_ref().and_then(Value::as_f64);
        let is_whole = |value: &Option<Value>| {
            let value = value.as_ref();
            value.is_none_or(|value| value.is_i64() || value.is_u64())
        };
        Range {
            min: number(&self.min).unwrap_or(0.0),
            max: number(&self.max).unwrap_or(100.0),
            is_whole: is_whole(&self.min) && is_whole(&self.max) && is_whole(&self.step),
        }
    }

    fn datetime(&self) -> Datetime {
        let text = |value: &Option<Value>| value.as_ref()?.as_str().map(str::to_owned);
        Datetime {
            mode: self.mode,
            min: text(&self.min),
            max: text(&self.max),
        }
    }
}

impl Field {
    /// `None` for a node that takes no value.
    pub(super) fn read(node: Node<'_>) -> Option<Self> {
        let kind = node.kind();
        if !kind.is_field() {
            return None;
        }
        let keys = Keys::deserialize(node.json()).unwrap_or_default();
        let length = Length {
            min: keys.min_length,
            max: keys.max_length,
        };
        let form = match kind {
            Kind::Checkbox => Form::Checkbox,
            Kind::Range => Form::Range(keys.range()),
            Kind::Datetime => Form::Datetime(keys.datetime()),
            Kind::Otp => Form::Otp(length),
            Kind::Select | Kind::Toggle => Form::Choice(Choice {
                allowed: keys.options.into_iter().map(|row| row.value).collect(),
                is_multiple: keys.is_multiple,
                is_select: kind == Kind::Select,
            }),
            _ => Form::Text {
                is_multiline: kind == Kind::Multiline,
                length,
            },
        };
        Some(Self {
            id: node.id()?.to_owned(),
            is_secret: node.is_secret(),
            default: node.default().cloned(),
            is_required: node.is_required(),
            form,
        })
    }

    /// `raw` in the type of the field, or what is wrong with it.
    pub(super) fn coerce(&self, raw: &Value) -> Result<Value, String> {
        let required = self.is_required;
        match &self.form {
            Form::Checkbox => checkbox(raw, required),
            Form::Choice(choice) if choice.is_multiple => choice.many(raw, required),
            Form::Choice(choice) => choice.one(raw, required),
            Form::Range(range) => range.coerce(raw),
            Form::Datetime(datetime) => datetime.coerce(raw, required),
            Form::Otp(length) => otp(*length, raw, required),
            Form::Text {
                is_multiline,
                length,
            } => {
                let text = text(raw).ok_or("must be text")?;
                let value = if *is_multiline { &text } else { text.trim() };
                if value.trim().is_empty() {
                    return if *is_multiline && !value.is_empty() && !required {
                        Ok(value.into())
                    } else {
                        blank(required)
                    };
                }
                length.check(value.encode_utf16().count() as u64, "characters")?;
                Ok(value.into())
            }
        }
    }
}

fn checkbox(raw: &Value, required: bool) -> Result<Value, String> {
    let is_word = |s: &str, word: &str, digit: &str| s.eq_ignore_ascii_case(word) || s == digit;
    let value = match raw {
        Value::Null => false,
        Value::Bool(value) => *value,
        Value::Number(number) if number.as_u64() == Some(1) => true,
        Value::Number(number) if number.as_u64() == Some(0) => false,
        Value::String(s) if is_word(s, "true", "1") => true,
        Value::String(s) if is_word(s, "false", "0") => false,
        _ => return Err("must be true or false".into()),
    };
    if required && !value {
        Err("must be checked".into())
    } else {
        Ok(value.into())
    }
}

fn blank(required: bool) -> Result<Value, String> {
    if required {
        Err("is required".into())
    } else {
        Ok(Value::Null)
    }
}

fn text(raw: &Value) -> Option<String> {
    match raw {
        Value::Null => Some(String::new()),
        Value::String(s) => Some(s.clone()),
        Value::Number(_) | Value::Bool(_) => Some(raw.to_string()),
        Value::Array(_) | Value::Object(_) => None,
    }
}

impl Length {
    fn check(self, size: u64, unit: &str) -> Result<(), String> {
        if let Some(min) = self.min.filter(|min| size < *min) {
            Err(format!("must be at least {min} {unit}"))
        } else if let Some(max) = self.max.filter(|max| size > *max) {
            Err(format!("must be at most {max} {unit}"))
        } else {
            Ok(())
        }
    }
}

fn otp(length: Length, raw: &Value, required: bool) -> Result<Value, String> {
    let text = text(raw).ok_or("must be a one-time code")?;
    let digits: String = text
        .chars()
        .filter(|c| !c.is_ascii_whitespace() && *c != '-')
        .collect();
    if digits.is_empty() {
        return blank(required);
    }
    if !digits.bytes().all(|c| c.is_ascii_digit()) {
        return Err("must be digits only".into());
    }
    let (min, max) = (length.min.unwrap_or(6), length.max.unwrap_or(6));
    let size = digits.len() as u64;
    if min == max && size != max {
        return Err(format!("must be {max} digits"));
    }
    let length = Length {
        min: Some(min),
        max: Some(max),
    };
    length.check(size, "digits")?;
    Ok(digits.into())
}

impl Choice {
    fn one(&self, raw: &Value, required: bool) -> Result<Value, String> {
        let value = match raw {
            Value::Null => "",
            Value::String(s) => s.trim(),
            _ => return Err("must be an option value".into()),
        };
        if value.is_empty() {
            return blank(required);
        }
        if self.allowed.iter().any(|allowed| allowed == value) {
            return Ok(value.into());
        }
        let mut allowed = self.allowed.clone();
        allowed.sort_unstable();
        Err(format!("must be one of {}", allowed.join(", ")))
    }

    fn many(&self, raw: &Value, required: bool) -> Result<Value, String> {
        const LIST: &str = "must be a list of option values";
        let values = match raw {
            Value::Null => &[][..],
            _ => raw.as_array().ok_or(LIST)?,
        };
        let picked: Option<BTreeSet<&str>> = values.iter().map(Value::as_str).collect();
        let picked = picked.ok_or(LIST)?;
        let is_known = |value: &str| self.allowed.iter().any(|allowed| allowed == value);
        let unknown = picked.iter().filter(|value| !is_known(value));
        let unknown: Vec<_> = unknown.copied().collect();
        if !unknown.is_empty() {
            return Err(format!("unknown option {}", unknown.join(", ")));
        }
        if self.is_select && picked.len() != values.len() {
            return Err("must not repeat options".into());
        }
        if required && picked.is_empty() {
            return blank(true);
        }
        let mut chosen = self.allowed.clone();
        chosen.retain(|value| picked.contains(value.as_str()));
        Ok(json!(chosen))
    }
}

impl Range {
    fn coerce(&self, raw: &Value) -> Result<Value, String> {
        let (min, max) = (self.min, self.max);
        let n = if raw.is_null() {
            Some(min)
        } else {
            raw.as_f64().or_else(|| raw.as_str()?.trim().parse().ok())
        };
        let n = n.filter(|n| n.is_finite()).ok_or("must be a number")?;
        if !(min..=max).contains(&n) {
            return Err(format!("must be between {min} and {max}"));
        }
        if self.is_whole {
            return Ok(json!((n + 0.5).floor() as i64));
        }
        Ok(json!(n))
    }
}

impl Datetime {
    fn coerce(&self, raw: &Value, required: bool) -> Result<Value, String> {
        let text = text(raw).ok_or("must be a date or a time")?;
        let value = text.trim();
        if value.is_empty() {
            return blank(required);
        }
        let (is_valid, format) = match self.mode {
            Mode::Time => (time(value), "HH:MM"),
            Mode::Date => (date(value), "YYYY-MM-DD"),
            Mode::Datetime => {
                let parts = value.split_once('T');
                let is_valid = parts.is_some_and(|(d, t)| date(d) && time(t));
                (is_valid, "YYYY-MM-DDTHH:MM")
            }
        };
        if !is_valid {
            return Err(format!("must have the form {format}"));
        }
        if let Some(min) = self.min.as_deref().filter(|min| value < *min) {
            return Err(format!("must not be before {min}"));
        }
        if let Some(max) = self.max.as_deref().filter(|max| value > *max) {
            return Err(format!("must not be after {max}"));
        }
        Ok(value.into())
    }
}

fn parts<const N: usize>(value: &str, sep: char, lengths: [usize; N]) -> Option<[u32; N]> {
    let mut values = value.split(sep);
    let mut out = [0; N];
    for (slot, len) in out.iter_mut().zip(lengths) {
        let value = values
            .next()
            .filter(|s| s.len() == len && s.bytes().all(|c| c.is_ascii_digit()))?;
        *slot = value.parse().ok()?;
    }
    values.next().is_none().then_some(out)
}

fn time(value: &str) -> bool {
    parts(value, ':', [2, 2]).is_some_and(|[h, m]| h < 24 && m < 60)
}

fn date(value: &str) -> bool {
    parts(value, '-', [4, 2, 2]).is_some_and(|[y, m, d]| {
        let max = match m {
            4 | 6 | 9 | 11 => 30,
            2 if y % 4 == 0 && (y % 100 != 0 || y % 400 == 0) => 29,
            2 => 28,
            1..=12 => 31,
            _ => 0,
        };
        (1..=max).contains(&d)
    })
}
