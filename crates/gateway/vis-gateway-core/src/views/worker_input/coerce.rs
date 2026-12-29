//! Convert an operator value to the type of its input field.

use std::collections::BTreeSet;
use vis_contract::{
    open::Number,
    view::{Component, ComponentRange, ComponentWord, DatetimeMode, InputValue},
};

/// The value in the type of its field, or what is wrong with it. An empty field has none.
type Coerced = Result<Option<InputValue>, String>;

/// One input of a form.
pub(super) struct Field {
    pub(super) id: String,
    pub(super) is_secret: bool,
    pub(super) default: Option<InputValue>,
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
    mode: DatetimeMode,
    min: Option<String>,
    max: Option<String>,
}

#[derive(Clone, Copy)]
struct Length {
    min: Option<u64>,
    max: Option<u64>,
}

impl Form {
    /// `None` for a node that takes no value.
    #[expect(
        clippy::wildcard_enum_match_arm,
        reason = "the contract has nine fields among all its nodes"
    )]
    fn read(node: &Component) -> Option<Self> {
        let text = |min, max| Self::Text {
            is_multiline: node.word() == ComponentWord::Multiline,
            length: Length { min, max },
        };
        Some(match node {
            Component::Checkbox(_) => Self::Checkbox,
            Component::Range(node) => Self::Range(node.as_ref().into()),
            Component::Datetime(node) => Self::Datetime(Datetime {
                mode: node.mode,
                min: node.min.clone(),
                max: node.max.clone(),
            }),
            Component::Otp(node) => Self::Otp(Length {
                min: Some(node.min_length),
                max: Some(node.max_length),
            }),
            Component::Select(node) => Self::Choice(Choice {
                allowed: node.options.iter().map(|row| row.value.clone()).collect(),
                is_multiple: node.is_multiple == Some(true),
                is_select: true,
            }),
            Component::Toggle(node) => Self::Choice(Choice {
                allowed: node.options.iter().map(|row| row.value.clone()).collect(),
                is_multiple: node.is_multiple == Some(true),
                is_select: false,
            }),
            Component::Multiline(node) => text(node.min_length, node.max_length),
            Component::Password(node) => text(node.min_length, node.max_length),
            Component::Plaintext(node) => text(node.min_length, node.max_length),
            _ => return None,
        })
    }
}

impl From<&ComponentRange> for Range {
    fn from(node: &ComponentRange) -> Self {
        let is_whole = |number: Number| matches!(number, Number::Whole(_));
        Self {
            min: node.min.as_f64(),
            max: node.max.as_f64(),
            is_whole: [node.min, node.max, node.step].into_iter().all(is_whole),
        }
    }
}

impl Field {
    /// `None` for a node that takes no value.
    pub(super) fn read(node: &Component) -> Option<Self> {
        Some(Self {
            id: node.id().to_owned(),
            is_secret: node.is_private(),
            default: node.default_value().into_value(),
            is_required: node.is_required(),
            form: Form::read(node)?,
        })
    }

    /// `raw` in the type of the field, or what is wrong with it.
    pub(super) fn coerce(&self, raw: Option<&InputValue>) -> Coerced {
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
                        Ok(Some(filled(value)))
                    } else {
                        blank(required)
                    };
                }
                length.check(value.encode_utf16().count() as u64, "characters")?;
                Ok(Some(filled(value)))
            }
        }
    }
}

fn filled(text: impl Into<String>) -> InputValue {
    InputValue::Text(text.into())
}

fn flag(text: &str) -> Option<bool> {
    let is_word = |word: &str, digit: &str| text.eq_ignore_ascii_case(word) || text == digit;
    if is_word("true", "1") {
        Some(true)
    } else {
        is_word("false", "0").then_some(false)
    }
}

fn checkbox(raw: Option<&InputValue>, required: bool) -> Coerced {
    let value = match raw {
        None | Some(InputValue::Number(Number::Whole(0))) => Some(false),
        Some(InputValue::Number(Number::Whole(1))) => Some(true),
        Some(InputValue::Flag(value)) => Some(*value),
        Some(InputValue::Text(text)) => flag(text),
        Some(InputValue::Number(_) | InputValue::List(_)) => None,
    };
    let value = value.ok_or("must be true or false")?;
    if required && !value {
        Err("must be checked".into())
    } else {
        Ok(Some(InputValue::Flag(value)))
    }
}

fn blank(required: bool) -> Coerced {
    if required {
        Err("is required".into())
    } else {
        Ok(None)
    }
}

fn text(raw: Option<&InputValue>) -> Option<String> {
    match raw {
        None => Some(String::new()),
        Some(InputValue::Text(text)) => Some(text.clone()),
        Some(InputValue::Flag(value)) => Some(value.to_string()),
        Some(InputValue::Number(number)) => vis_codec::json::to_string(number).ok(),
        Some(InputValue::List(_)) => None,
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

fn otp(length: Length, raw: Option<&InputValue>, required: bool) -> Coerced {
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
    Ok(Some(filled(digits)))
}

impl Choice {
    fn one(&self, raw: Option<&InputValue>, required: bool) -> Coerced {
        let value = match raw {
            None => "",
            Some(InputValue::Text(text)) => text.trim(),
            Some(InputValue::Flag(_) | InputValue::Number(_) | InputValue::List(_)) => {
                return Err("must be an option value".into());
            }
        };
        if value.is_empty() {
            return blank(required);
        }
        if self.allowed.iter().any(|allowed| allowed == value) {
            return Ok(Some(filled(value)));
        }
        let mut allowed = self.allowed.clone();
        allowed.sort_unstable();
        Err(format!("must be one of {}", allowed.join(", ")))
    }

    fn many(&self, raw: Option<&InputValue>, required: bool) -> Coerced {
        let values = match raw {
            None => &[][..],
            Some(InputValue::List(values)) => values,
            Some(InputValue::Flag(_) | InputValue::Number(_) | InputValue::Text(_)) => {
                return Err("must be a list of option values".into());
            }
        };
        let picked: BTreeSet<&str> = values.iter().map(String::as_str).collect();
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
        Ok(Some(InputValue::List(chosen)))
    }
}

impl Range {
    fn coerce(&self, raw: Option<&InputValue>) -> Coerced {
        let (min, max) = (self.min, self.max);
        let n = match raw {
            None => Some(min),
            Some(InputValue::Number(number)) => Some(number.as_f64()),
            Some(InputValue::Text(text)) => text.trim().parse().ok(),
            Some(InputValue::Flag(_) | InputValue::List(_)) => None,
        };
        let n = n.filter(|n| n.is_finite()).ok_or("must be a number")?;
        if !(min..=max).contains(&n) {
            return Err(format!("must be between {min} and {max}"));
        }
        let number = if self.is_whole {
            Number::Whole((n + 0.5).floor() as i64)
        } else {
            Number::Real(n)
        };
        Ok(Some(InputValue::Number(number)))
    }
}

impl Datetime {
    fn coerce(&self, raw: Option<&InputValue>, required: bool) -> Coerced {
        let text = text(raw).ok_or("must be a date or a time")?;
        let value = text.trim();
        if value.is_empty() {
            return blank(required);
        }
        let (is_valid, format) = match self.mode {
            DatetimeMode::Time => (time(value), "HH:MM"),
            DatetimeMode::Date => (date(value), "YYYY-MM-DD"),
            DatetimeMode::Datetime => {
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
        Ok(Some(filled(value)))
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
