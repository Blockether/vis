//! The arguments of a call, before a service reads them as its type.

use super::Error;
use crate::runtime::Object;
use serde::{Deserialize, Deserializer};
use serde_json::Value;
use vis_contract::runtime::{FileErrorKind, ToolParameter, ToolParameterKind};

/// The arguments as a runtime sent them. It gives each one by its place, by its name, or some of
/// them this and some of them that way.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Arguments {
    pub positional: Vec<Value>,
    pub named: Object,
}

impl From<Object> for Arguments {
    fn from(named: Object) -> Self {
        Self {
            positional: Vec::new(),
            named,
        }
    }
}

impl From<Vec<Value>> for Arguments {
    fn from(positional: Vec<Value>) -> Self {
        Self {
            positional,
            named: Object::new(),
        }
    }
}

impl Arguments {
    /// Put each argument under its name in `parameters`. From here on a call has names only.
    ///
    /// # Errors
    /// What is wrong with the call: each missing, unknown or repeated argument.
    pub fn bind(self, parameters: &[ToolParameter]) -> Result<Object, String> {
        let Self {
            positional,
            mut named,
        } = self;
        let mut faults = Vec::new();
        let given = positional.len();
        let mut places = positional.into_iter();
        for ToolParameter { name, kind, .. } in parameters {
            let value = match kind {
                ToolParameterKind::PositionalOnly | ToolParameterKind::PositionalOrKeyword => {
                    places.next()
                }
                ToolParameterKind::VarPositional if places.len() > 0 => {
                    Some(places.by_ref().collect())
                }
                // Without a rest, the name can still give the list.
                ToolParameterKind::VarPositional
                | ToolParameterKind::KeywordOnly
                | ToolParameterKind::VarKeyword => None,
            };
            if let Some(value) = value
                && named.insert(name.clone(), value).is_some()
            {
                faults.push(format!("\"{}\" given twice", shown(name)));
            }
        }
        let extra = places.count();
        if extra > 0 {
            let most = given.saturating_sub(extra);
            faults.push(format!("{given} arguments by position, it takes {most}"));
        }
        let missing = parameters
            .iter()
            .filter(|param| param.required && !named.contains_key(&param.name));
        faults.extend(missing.map(|param| format!("missing required \"{}\"", shown(&param.name))));
        let is_open = parameters
            .iter()
            .any(|param| param.kind == ToolParameterKind::VarKeyword);
        for (key, value) in &named {
            match parameters.iter().find(|param| param.name == *key) {
                Some(param)
                    if param.kind == ToolParameterKind::VarPositional && !value.is_array() =>
                {
                    faults.push(format!("\"{}\" takes a list", shown(key)));
                }
                None if !is_open => faults.push(format!("unknown \"{}\"", shown(key))),
                Some(_) | None => {}
            }
        }
        if faults.is_empty() {
            return Ok(named);
        }
        let names: Vec<_> = parameters.iter().map(|param| shown(&param.name)).collect();
        let takes = if names.is_empty() {
            "It takes no arguments.".to_owned()
        } else {
            format!("It takes {}.", names.join(", "))
        };
        Err(format!("{}. {takes}", faults.join(", ")))
    }
}

/// A name as a fault names it: clipped, never a value that a caller wrote.
fn shown(text: &str) -> &str {
    text.char_indices()
        .nth(64)
        .and_then(|(at, _)| text.get(..at))
        .unwrap_or(text)
}

/// A whole number that is not negative. A larger one than a count holds stands for the largest.
pub(super) fn whole(value: &Value) -> Option<usize> {
    let number = value.as_number()?;
    if let Some(count) = number.as_u64() {
        return Some(usize::try_from(count).unwrap_or(usize::MAX));
    }
    let digits = number.to_string();
    digits
        .bytes()
        .all(|byte| byte.is_ascii_digit())
        .then_some(usize::MAX)
}

/// Any value but null and false sets a switch.
pub(super) fn switch<'de, D: Deserializer<'de>>(from: D) -> Result<bool, D::Error> {
    let value = Value::deserialize(from)?;
    Ok(!matches!(value, Value::Null | Value::Bool(false)))
}

/// A text, empty when it is absent or something else.
pub(super) fn text<'de, D: Deserializer<'de>>(from: D) -> Result<String, D::Error> {
    vis_contract::foreign::text(from).map(std::borrow::Cow::into_owned)
}

/// The text of a value, when it is one.
pub(super) fn into_text(value: Value) -> Option<String> {
    if let Value::String(text) = value {
        Some(text)
    } else {
        None
    }
}

/// The value as the code of a call shows it.
pub(super) fn literal(value: &Value) -> String {
    match value {
        Value::Null => "None".into(),
        Value::Bool(true) => "True".into(),
        Value::Bool(false) => "False".into(),
        Value::String(text) if !text.contains('\'') => format!(
            "'{}'",
            text.replace('\\', "\\\\")
                .replace('\n', "\\n")
                .replace('\r', "\\r")
                .replace('\t', "\\t")
        ),
        Value::Array(values) => {
            let values: Vec<_> = values.iter().map(literal).collect();
            format!("[{}]", values.join(", "))
        }
        Value::String(_) | Value::Number(_) | Value::Object(_) => value.to_string(),
    }
}

/// How much of a long result one call gives.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Extent {
    /// One page.
    #[default]
    Page,
    /// This many pages as one text.
    Pages(usize),
    /// Every page as one text.
    Whole,
}

impl Extent {
    /// `max_pages`: absent for one page, null for all of them.
    pub(super) fn read(max_pages: Option<&Value>) -> Result<Self, Error> {
        match max_pages {
            None => Ok(Self::Page),
            Some(Value::Null) => Ok(Self::Whole),
            Some(value) => whole(value)
                .filter(|count| *count > 0)
                .map(Self::Pages)
                .ok_or_else(|| {
                    Error::file(
                        FileErrorKind::ValueError,
                        "The page count must be positive.",
                    )
                }),
        }
    }

    /// The most pages of the call.
    pub const fn pages(self) -> usize {
        match self {
            Self::Page => 1,
            Self::Pages(count) => count,
            Self::Whole => usize::MAX,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn parameters(rows: &[(&str, ToolParameterKind, bool)]) -> Vec<ToolParameter> {
        let row = |(name, kind, required): &(&str, ToolParameterKind, bool)| ToolParameter {
            name: (*name).into(),
            kind: *kind,
            required: *required,
        };
        rows.iter().map(row).collect()
    }

    fn call(positional: Value, named: Value) -> Arguments {
        let (Value::Array(positional), Value::Object(named)) = (positional, named) else {
            panic!("a list and a map");
        };
        Arguments { positional, named }
    }

    #[test]
    fn places_and_names_give_the_same_call() {
        use ToolParameterKind::{KeywordOnly, PositionalOnly, PositionalOrKeyword};
        let takes = parameters(&[
            ("path", PositionalOnly, true),
            ("start", PositionalOrKeyword, false),
            ("limit", KeywordOnly, false),
        ]);
        let expected = json!({"path":"a","start":null,"limit":3});
        for (places, names) in [
            (json!([]), json!({"path":"a","start":null,"limit":3})),
            (json!(["a"]), json!({"start":null,"limit":3})),
            (json!(["a", null]), json!({"limit":3})),
        ] {
            assert_eq!(json!(call(places, names).bind(&takes).unwrap()), expected);
        }
        for (places, names, fault) in [
            (
                json!(["a"]),
                json!({"path":"b"}),
                "\"path\" given twice. It takes path, start, limit.",
            ),
            (
                json!(["a", 1, 2]),
                json!({}),
                "3 arguments by position, it takes 2. It takes path, start, limit.",
            ),
            (
                json!([]),
                json!({"end":1}),
                "missing required \"path\", unknown \"end\". It takes path, start, limit.",
            ),
        ] {
            assert_eq!(call(places, names).bind(&takes).unwrap_err(), fault);
        }
    }

    #[test]
    fn a_rest_of_places_is_one_list_and_open_names_pass() {
        use ToolParameterKind::{PositionalOrKeyword, VarKeyword, VarPositional};
        let takes = parameters(&[
            ("a", PositionalOrKeyword, false),
            ("more", VarPositional, false),
            ("options", VarKeyword, false),
        ]);
        let bound = |places, names| call(places, names).bind(&takes).map(|names| json!(names));
        assert_eq!(
            bound(json!([1, 2, 3]), json!({"x":4})),
            Ok(json!({"a":1,"more":[2,3],"x":4}))
        );
        assert_eq!(
            bound(json!([]), json!({"more":[2]})),
            Ok(json!({"more":[2]}))
        );
        let faults = bound(json!([]), json!({"more":2})).unwrap_err();
        assert!(faults.starts_with("\"more\" takes a list."), "{faults}");
    }

    #[test]
    fn a_fault_clips_the_name_that_a_caller_wrote() {
        let faults = Arguments::from(Object::from_iter([("ż".repeat(100), Value::Null)]))
            .bind(&[])
            .unwrap_err();
        let name = "ż".repeat(64);
        assert_eq!(
            faults,
            format!("unknown \"{name}\". It takes no arguments.")
        );
    }

    #[test]
    fn a_count_is_digits_only_and_a_huge_one_stands_for_the_largest() {
        let huge: Value = serde_json::from_str("36893488147419103232").unwrap();
        assert_eq!(whole(&huge), Some(usize::MAX));
        assert_eq!(whole(&json!(0)), Some(0));
        for wrong in [json!(-1), json!(1.0), json!("1"), json!(null), json!(true)] {
            assert_eq!(whole(&wrong), None, "{wrong}");
        }
    }
}
