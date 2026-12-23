//! Limits of one turn: a tool call that fails again with the same error.
//! Pure decisions. The driver applies them.

use crate::transcript::{Form, Step};
use serde_json::Value;
use std::collections::BTreeMap;

/// Default count of identical failures of one tool call that ends the turn.
pub const DEFAULT_REPEATED_FAILURES: u32 = 3;

/// The limits of one turn.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TurnLimits {
    /// The turn ends when one tool call fails this many times with the same
    /// error. A value below 2 turns the guard off.
    pub repeated_failures: u32,
}

impl Default for TurnLimits {
    fn default() -> Self {
        Self {
            repeated_failures: DEFAULT_REPEATED_FAILURES,
        }
    }
}

impl TurnLimits {
    /// No limit. A host without a configuration can use this.
    pub const NONE: Self = Self {
        repeated_failures: 0,
    };

    /// Read the validated `turn_limits` block. A missing key keeps its default.
    /// The value `0` turns that limit off.
    #[must_use]
    pub fn from_config(block: &Value) -> Self {
        let mut limits = Self::default();
        let read = |key: &str| block.get(key).and_then(Value::as_u64);
        if let Some(n) = read("max_repeated_failures") {
            limits.repeated_failures = u32::try_from(n).unwrap_or(u32::MAX);
        }
        limits
    }
}

/// What the guard does with the result of one tool call.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Verdict {
    /// Not a repeated failure: keep the result.
    Keep,
    /// The same call failed before with the same error: give the model this
    /// short result in place of the full one.
    Repeat(String),
    /// The failure count reached the limit: give this result and end the turn.
    Stop { result: String, reason: String },
}

/// Counts tool calls of one turn that fail again with the same error, with no
/// successful call in between.
#[derive(Debug, Default)]
pub(crate) struct RepeatGuard {
    limit: u32,
    source_key: String,
    /// Call key -> (normalized error, count of failures with that error).
    failures: BTreeMap<String, (String, u32)>,
}

impl RepeatGuard {
    pub(crate) fn new(limit: u32, source_key: &str, steps: &[Step]) -> Self {
        let mut guard = Self {
            limit,
            source_key: source_key.into(),
            failures: BTreeMap::new(),
        };
        // A resumed turn keeps the count of its saved steps.
        for form in steps.iter().flat_map(|step| &step.forms) {
            guard.observe(form);
        }
        guard
    }

    /// Record the result of `form` and say what to do with it.
    pub(crate) fn observe(&mut self, form: &Form) -> Verdict {
        if self.limit < 2 || form.result.fatal {
            return Verdict::Keep;
        }
        let key = call_key(&form.call.name, &form.call.input, &self.source_key);
        let Some(error) = form.result.error.as_deref().map(normalize_error) else {
            // Any successful call is progress: every failure counts again from one.
            self.failures.clear();
            return Verdict::Keep;
        };
        let count = match self.failures.get_mut(&key) {
            Some((seen, count)) if *seen == error => {
                *count = count.saturating_add(1);
                *count
            }
            _ => {
                self.failures.insert(key, (error, 1));
                return Verdict::Keep;
            }
        };
        let name = &form.call.name;
        let shown = crate::reducer::bounded(&first_line(&error, 300));
        if count >= self.limit {
            return Verdict::Stop {
                result: format!(
                    "This exact {name} call failed {count} times in this turn with the same \
                     error: {shown}\nThe turn is stopped."
                ),
                reason: format!(
                    "The turn stopped: the model sent the same {name} call {count} times, and \
                     it failed each time with the same error: {shown}\nChange the request or \
                     fix the cause, then try again."
                ),
            };
        }
        Verdict::Repeat(format!(
            "This exact {name} call already failed in this turn with the same error: {shown}\n\
             Do not send it again. Change your approach, or stop and report the problem."
        ))
    }
}

/// The tool name and its arguments, with object keys in sorted order and
/// string values without leading or trailing white space.
fn call_key(name: &str, input: &Value, source_key: &str) -> String {
    fn canonical(value: &Value) -> Value {
        match value {
            Value::Object(map) => {
                let sorted: BTreeMap<_, _> = map.iter().map(|(k, v)| (k, canonical(v))).collect();
                Value::Object(sorted.into_iter().map(|(k, v)| (k.clone(), v)).collect())
            }
            Value::Array(items) => Value::Array(items.iter().map(canonical).collect()),
            Value::String(text) => Value::String(text.trim().to_owned()),
            Value::Null | Value::Bool(_) | Value::Number(_) => value.clone(),
        }
    }
    let mut args = canonical(input);
    // Only a call with source code carries the comment of the host.
    if let Some(fields) = args.as_object_mut()
        && fields.contains_key(source_key)
    {
        fields.remove("comment");
    }
    format!("{name}\u{0}{args}")
}

fn normalize_error(error: &str) -> String {
    error.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn first_line(text: &str, max_chars: usize) -> String {
    let line = text.lines().next().unwrap_or_default();
    if line.chars().count() > max_chars {
        let mut cut: String = line.chars().take(max_chars).collect();
        cut.push_str("...");
        cut
    } else {
        line.to_owned()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::transcript::ToolResult;
    use serde_json::json;
    use vis_llm_providers::canonical::ToolCall;

    fn form(input: Value, error: Option<&str>) -> Form {
        Form {
            call: ToolCall {
                id: "c".into(),
                name: "py3".into(),
                input,
            },
            code: String::new(),
            display_language: None,
            started_at: None,
            finished_at: 0,
            result: ToolResult {
                error: error.map(str::to_owned),
                ..ToolResult::default()
            },
        }
    }

    #[test]
    fn key_order_and_outer_space_do_not_change_the_call() {
        assert_eq!(
            call_key(
                "py3",
                &json!({"code":"print(1)","comment":"Counts the rows"}),
                "code"
            ),
            call_key("py3", &json!({"code":"print(1)"}), "code")
        );
        assert_eq!(
            call_key("py3", &json!({"a":1,"code":"x = 1\n"}), "code"),
            call_key("py3", &json!({"code":"x = 1","a":1}), "code")
        );
        assert_ne!(
            call_key("py3", &json!({"code":"x = 1"}), "code"),
            call_key("py3", &json!({"code":"x = 2"}), "code")
        );
        // A tool without source code owns an argument with this name.
        assert_ne!(
            call_key("reply", &json!({"id":1,"comment":"a"}), "code"),
            call_key("reply", &json!({"id":1,"comment":"b"}), "code")
        );
    }

    #[test]
    fn config_zero_turns_a_limit_off_and_missing_keys_keep_defaults() {
        let limits = TurnLimits::from_config(&json!({"max_repeated_failures":5}));
        assert_eq!(limits.repeated_failures, 5);
        assert_eq!(TurnLimits::from_config(&Value::Null), TurnLimits::default());
    }

    #[test]
    fn the_config_schema_accepts_the_limits_and_refuses_one_repeat() {
        assert!(
            vis_config::validate(&json!({"turn_limits":{
                "max_tokens":5,"max_repeated_failures":0}}))
            .is_ok()
        );
        assert!(vis_config::validate(&json!({"turn_limits":{"max_iterations":0}})).is_err());
        assert!(vis_config::validate(&json!({"turn_limits":{"max_repeated_failures":2}})).is_ok());
        assert!(vis_config::validate(&json!({"turn_limits":{"max_repeated_failures":1}})).is_err());
        assert!(vis_config::validate(&json!({"turn_limits":{"other":1}})).is_err());
    }

    #[test]
    fn a_success_or_another_error_resets_the_count() {
        let mut guard = RepeatGuard::new(3, "code", &[]);
        let call = json!({"code":"open('/proc/self/uid_map')"});
        assert_eq!(guard.observe(&form(call.clone(), Some("E"))), Verdict::Keep);
        assert!(matches!(
            guard.observe(&form(call.clone(), Some("E"))),
            Verdict::Repeat(_)
        ));
        assert_eq!(guard.observe(&form(call.clone(), None)), Verdict::Keep);
        assert_eq!(guard.observe(&form(call.clone(), Some("E"))), Verdict::Keep);
        assert_eq!(guard.observe(&form(call.clone(), Some("F"))), Verdict::Keep);
        assert!(matches!(
            guard.observe(&form(call.clone(), Some("F"))),
            Verdict::Repeat(_)
        ));
        assert!(matches!(
            guard.observe(&form(call, Some("F"))),
            Verdict::Stop { .. }
        ));
    }

    #[test]
    fn any_success_between_failures_resets_every_count() {
        // A model that fails the same call between successful other calls is
        // making progress (session 02d66702): the turn goes on.
        let mut guard = RepeatGuard::new(3, "code", &[]);
        let bad = json!({"code":"print(sh(``).out)"});
        for step in 0..5 {
            assert_eq!(
                guard.observe(&form(bad.clone(), Some("invalid syntax"))),
                Verdict::Keep
            );
            assert_eq!(
                guard.observe(&form(json!({"code": format!("x = {step}")}), None)),
                Verdict::Keep
            );
        }
    }
}
