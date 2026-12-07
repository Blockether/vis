//! Convert an operator value to the type of its input field.

use serde_json::{Value, json};

pub(super) fn value(field: &Value, raw: &Value) -> Result<Value, String> {
    let required = field["is_required"] == true;
    match field["type"].as_str() {
        Some("checkbox") => {
            let value = match raw {
                Value::Null => false,
                Value::Bool(value) => *value,
                Value::Number(number) if number.as_u64() == Some(1) => true,
                Value::Number(number) if number.as_u64() == Some(0) => false,
                Value::String(s) if s.eq_ignore_ascii_case("true") || s == "1" => true,
                Value::String(s) if s.eq_ignore_ascii_case("false") || s == "0" => false,
                _ => return Err("must be true or false".into()),
            };
            if required && !value {
                Err("must be checked".into())
            } else {
                Ok(value.into())
            }
        }
        Some("select" | "toggle") => choice(field, raw, required),
        Some("range") => range(field, raw),
        Some("datetime") => {
            let text = text(raw).ok_or("must be a date or a time")?;
            let value = text.trim();
            if value.is_empty() {
                return blank(required);
            }
            let mode = field["mode"].as_str().unwrap_or("date");
            let (valid, format) = match mode {
                "time" => (time(value), "HH:MM"),
                "datetime" => (
                    value
                        .split_once('T')
                        .is_some_and(|(d, t)| date(d) && time(t)),
                    "YYYY-MM-DDTHH:MM",
                ),
                _ => (date(value), "YYYY-MM-DD"),
            };
            if !valid {
                return Err(format!("must have the form {format}"));
            }
            if let Some(lo) = field["min"].as_str()
                && value < lo
            {
                return Err(format!("must not be before {lo}"));
            }
            if let Some(hi) = field["max"].as_str()
                && value > hi
            {
                return Err(format!("must not be after {hi}"));
            }
            Ok(value.into())
        }
        Some("otp") => otp(field, raw, required),
        _ => {
            let text = text(raw).ok_or("must be text")?;
            let multiline = field["type"] == "multiline";
            let value = if multiline { &text } else { text.trim() };
            if value.trim().is_empty() {
                return if multiline && !value.is_empty() && !required {
                    Ok(value.into())
                } else {
                    blank(required)
                };
            }
            length(field, value.encode_utf16().count() as u64)?;
            Ok(value.into())
        }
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
        _ => None,
    }
}

fn length(field: &Value, size: u64) -> Result<(), String> {
    if let Some(min) = field["min_length"].as_u64()
        && size < min
    {
        Err(format!("must be at least {min} characters"))
    } else if let Some(max) = field["max_length"].as_u64()
        && size > max
    {
        Err(format!("must be at most {max} characters"))
    } else {
        Ok(())
    }
}

fn otp(field: &Value, raw: &Value, required: bool) -> Result<Value, String> {
    let digits: String = text(raw)
        .ok_or("must be a one-time code")?
        .chars()
        .filter(|c| !c.is_ascii_whitespace() && *c != '-')
        .collect();
    if digits.is_empty() {
        return blank(required);
    }
    if !digits.bytes().all(|c| c.is_ascii_digit()) {
        return Err("must be digits only".into());
    }
    let lo = field["min_length"].as_u64().unwrap_or(6);
    let hi = field["max_length"].as_u64().unwrap_or(6);
    let size = digits.len() as u64;
    if lo == hi && size != hi {
        return Err(format!("must be {hi} digits"));
    }
    if size < lo {
        return Err(format!("must be at least {lo} digits"));
    }
    if size > hi {
        return Err(format!("must be at most {hi} digits"));
    }
    Ok(digits.into())
}

fn choice(field: &Value, raw: &Value, required: bool) -> Result<Value, String> {
    let allowed: Vec<_> = field["options"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| row["value"].as_str())
        .collect();
    if field["is_multiple"] != true {
        let value = match raw {
            Value::Null => return blank(required),
            Value::String(s) => s.trim(),
            _ => return Err("must be an option value".into()),
        };
        if value.is_empty() {
            return blank(required);
        }
        if !allowed.contains(&value) {
            let mut list = allowed;
            list.sort_unstable();
            return Err(format!("must be one of {}", list.join(", ")));
        }
        return Ok(value.into());
    }
    let values = if raw.is_null() {
        &[][..]
    } else {
        raw.as_array().ok_or("must be a list of option values")?
    };
    let mut picked = std::collections::BTreeSet::new();
    let mut unknown = std::collections::BTreeSet::new();
    for value in values {
        let value = value.as_str().ok_or("must be a list of option values")?;
        picked.insert(value);
        if !allowed.contains(&value) {
            unknown.insert(value);
        }
    }
    if !unknown.is_empty() {
        return Err(format!(
            "unknown option {}",
            unknown.into_iter().collect::<Vec<_>>().join(", ")
        ));
    }
    if field["type"] == "select" && picked.len() != values.len() {
        return Err("must not repeat options".into());
    }
    if required && picked.is_empty() {
        return blank(true);
    }
    Ok(json!(
        allowed
            .into_iter()
            .filter(|v| picked.contains(v))
            .collect::<Vec<_>>()
    ))
}

fn range(field: &Value, raw: &Value) -> Result<Value, String> {
    let lo = field["min"].as_f64().unwrap_or(0.0);
    let hi = field["max"].as_f64().unwrap_or(100.0);
    let n = if raw.is_null() {
        Some(lo)
    } else {
        raw.as_f64().or_else(|| raw.as_str()?.trim().parse().ok())
    };
    let n = n.filter(|n| n.is_finite()).ok_or("must be a number")?;
    if !(lo..=hi).contains(&n) {
        return Err(format!("must be between {lo} and {hi}"));
    }
    if ["min", "max", "step"]
        .iter()
        .all(|key| field.get(*key).is_none_or(|v| v.is_i64() || v.is_u64()))
    {
        return Ok(json!((n + 0.5).floor() as i64));
    }
    Ok(json!(n))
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
