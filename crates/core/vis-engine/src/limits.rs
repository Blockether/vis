//! Limits of one turn: model calls, tokens, and a tool call that fails again
//! with the same error. Pure decisions. The driver applies them.

use crate::transcript::{Form, Step};
use serde_json::Value;
use std::collections::BTreeMap;

/// Default limit of model calls in one turn.
pub const DEFAULT_MAX_ITERATIONS: u64 = 200;
/// Default limit of provider tokens (input and output) in one turn.
pub const DEFAULT_MAX_TOKENS: u64 = 20_000_000;
/// Default count of identical failures of one tool call that ends the turn.
pub const DEFAULT_REPEATED_FAILURES: u32 = 3;

/// The limits of one turn. `None` or `0` turns a limit off.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TurnLimits {
    pub max_iterations: Option<u64>,
    pub max_tokens: Option<u64>,
    /// The turn ends when one tool call fails this many times with the same
    /// error. A value below 2 turns the guard off.
    pub repeated_failures: u32,
}

impl Default for TurnLimits {
    fn default() -> Self {
        Self {
            max_iterations: Some(DEFAULT_MAX_ITERATIONS),
            max_tokens: Some(DEFAULT_MAX_TOKENS),
            repeated_failures: DEFAULT_REPEATED_FAILURES,
        }
    }
}

impl TurnLimits {
    /// No limit. A host without a configuration can use this.
    pub const NONE: Self = Self {
        max_iterations: None,
        max_tokens: None,
        repeated_failures: 0,
    };

    /// Read the validated `turn_limits` block. A missing key keeps its default.
    /// The value `0` turns that limit off.
    #[must_use]
    pub fn from_config(block: &Value) -> Self {
        let mut limits = Self::default();
        let read = |key: &str| block.get(key).and_then(Value::as_u64);
        if let Some(n) = read("max_iterations") {
            limits.max_iterations = (n > 0).then_some(n);
        }
        if let Some(n) = read("max_tokens") {
            limits.max_tokens = (n > 0).then_some(n);
        }
        if let Some(n) = read("max_repeated_failures") {
            limits.repeated_failures = u32::try_from(n).unwrap_or(u32::MAX);
        }
        limits
    }

    pub(crate) fn iterations_reached(&self, iterations: u64) -> Option<String> {
        let max = self.max_iterations.filter(|max| *max > 0)?;
        (iterations >= max).then(|| {
            format!(
                "The turn stopped: it reached its limit of {max} model calls. \
                 To allow more, raise turn_limits.max_iterations."
            )
        })
    }

    pub(crate) fn tokens_reached(&self, steps: &[Step]) -> Option<String> {
        let max = self.max_tokens.filter(|max| *max > 0)?;
        let used = steps
            .iter()
            .filter_map(|step| step.usage.as_ref())
            .fold(0u64, |sum, usage| {
                sum.saturating_add(usage.input.saturating_add(usage.output))
            });
        (used >= max).then(|| {
            format!(
                "The turn stopped: it used {used} provider tokens, and its limit is {max}. \
                 To allow more, raise turn_limits.max_tokens."
            )
        })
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

/// Counts tool calls of one turn that fail again with the same error.
#[derive(Debug, Default)]
pub(crate) struct RepeatGuard {
    limit: u32,
    /// Call key -> (normalized error, count of failures with that error).
    failures: BTreeMap<String, (String, u32)>,
}

impl RepeatGuard {
    pub(crate) fn new(limit: u32, steps: &[Step]) -> Self {
        let mut guard = Self {
            limit,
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
        let key = call_key(&form.call.name, &form.call.input);
        let Some(error) = form.result.error.as_deref().map(normalize_error) else {
            // A successful call clears its record: later failures count again from one.
            self.failures.remove(&key);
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
fn call_key(name: &str, input: &Value) -> String {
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
    format!("{name}\u{0}{}", canonical(input))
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
    use vis_providers::canonical::ToolCall;

    fn form(input: Value, error: Option<&str>) -> Form {
        Form {
            call: ToolCall {
                id: "c".into(),
                name: "py3".into(),
                input,
            },
            code: String::new(),
            display_language: None,
            started_at_ms: None,
            finished_at_ms: 0,
            result: ToolResult {
                error: error.map(str::to_owned),
                ..ToolResult::default()
            },
        }
    }

    #[test]
    fn key_order_and_outer_space_do_not_change_the_call() {
        assert_eq!(
            call_key("py3", &json!({"a":1,"code":"x = 1\n"})),
            call_key("py3", &json!({"code":"x = 1","a":1}))
        );
        assert_ne!(
            call_key("py3", &json!({"code":"x = 1"})),
            call_key("py3", &json!({"code":"x = 2"}))
        );
    }

    #[test]
    fn config_zero_turns_a_limit_off_and_missing_keys_keep_defaults() {
        let limits =
            TurnLimits::from_config(&json!({"max_iterations":0,"max_repeated_failures":5}));
        assert_eq!(limits.max_iterations, None);
        assert_eq!(limits.max_tokens, Some(DEFAULT_MAX_TOKENS));
        assert_eq!(limits.repeated_failures, 5);
        assert_eq!(TurnLimits::from_config(&Value::Null), TurnLimits::default());
    }

    #[test]
    fn the_config_schema_accepts_the_limits_and_refuses_one_repeat() {
        assert!(
            vis_config::validate(&json!({"turn_limits":{
                "max_iterations":0,"max_tokens":5,"max_repeated_failures":0}}))
            .is_ok()
        );
        assert!(vis_config::validate(&json!({"turn_limits":{"max_repeated_failures":2}})).is_ok());
        assert!(vis_config::validate(&json!({"turn_limits":{"max_repeated_failures":1}})).is_err());
        assert!(vis_config::validate(&json!({"turn_limits":{"other":1}})).is_err());
    }

    #[test]
    fn a_success_or_another_error_resets_the_count() {
        let mut guard = RepeatGuard::new(3, &[]);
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
}
