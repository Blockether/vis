//! The part of the OpenAI Chat protocol that the fake models of the benchmarks speak.

use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::Value;

use super::provider::MODEL;

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum Role {
    Assistant,
    Tool,
    User,
    #[serde(other)]
    Other,
}

/// A request of the gateway.
#[derive(Debug, Deserialize)]
pub(crate) struct Request {
    #[serde(default)]
    pub(crate) messages: Vec<Message>,
    #[serde(default)]
    pub(crate) tools: Vec<IgnoredAny>,
}

#[derive(Debug, Deserialize)]
pub(crate) struct Message {
    pub(crate) role: Role,
    /// A text or a list of parts.
    #[serde(default)]
    content: Value,
    #[serde(default)]
    pub(crate) tool_calls: Option<IgnoredAny>,
}

impl Message {
    /// The content as JSON, to find a marker in it.
    pub(crate) fn text(&self) -> String {
        self.content.to_string()
    }
}

/// The answer to `GET /models`.
pub(crate) const MODELS: &str =
    r#"{"object":"list","data":[{"id":"bench-local","object":"model"}]}"#;

/// The last line of a stream.
pub(crate) const DONE: &str = "data: [DONE]\n\n";

#[derive(Debug, Serialize)]
struct Chunk<'a> {
    id: &'static str,
    model: &'static str,
    created: u64,
    object: &'static str,
    choices: &'a [Choice<'a>],
    #[serde(skip_serializing_if = "Option::is_none")]
    usage: Option<Usage>,
}

#[derive(Debug, Serialize)]
struct Choice<'a> {
    index: u64,
    delta: Delta<'a>,
    finish_reason: Option<Finish>,
}

/// The new part of an answer.
#[derive(Debug, Default, Serialize)]
pub(crate) struct Delta<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    role: Option<Role>,
    #[serde(skip_serializing_if = "Option::is_none")]
    content: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_calls: Option<[ToolCall<'a>; 1]>,
}

#[derive(Debug, Serialize)]
struct ToolCall<'a> {
    index: u64,
    id: &'a str,
    #[serde(rename = "type")]
    kind: &'static str,
    function: Function<'a>,
}

#[derive(Debug, Serialize)]
struct Function<'a> {
    name: &'a str,
    arguments: &'a str,
}

#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Finish {
    Stop,
    ToolCalls,
}

#[derive(Clone, Copy, Debug, Serialize)]
pub(crate) struct Usage {
    pub(crate) prompt_tokens: u64,
    pub(crate) completion_tokens: u64,
    pub(crate) total_tokens: u64,
}

impl<'a> Delta<'a> {
    pub(crate) fn assistant() -> Self {
        Self {
            role: Some(Role::Assistant),
            ..Self::default()
        }
    }

    pub(crate) fn text(text: &'a str) -> Self {
        Self {
            content: Some(text),
            ..Self::default()
        }
    }

    pub(crate) fn call(id: &'a str, name: &'a str, arguments: &'a str) -> Self {
        Self {
            tool_calls: Some([ToolCall {
                index: 0,
                id,
                kind: "function",
                function: Function { name, arguments },
            }]),
            ..Self::default()
        }
    }
}

fn frame(choices: &[Choice<'_>], usage: Option<Usage>) -> serde_json::Result<String> {
    let chunk = Chunk {
        id: "chatcmpl_bench",
        model: MODEL,
        created: 0,
        object: "chat.completion.chunk",
        choices,
        usage,
    };
    Ok(format!("data: {}\n\n", serde_json::to_string(&chunk)?))
}

/// The event with a new part of the answer.
pub(crate) fn part(delta: Delta<'_>) -> serde_json::Result<String> {
    let choice = Choice {
        index: 0,
        delta,
        finish_reason: None,
    };
    frame(&[choice], None)
}

/// The event that ends the answer.
pub(crate) fn finish(reason: Finish) -> serde_json::Result<String> {
    let choice = Choice {
        index: 0,
        delta: Delta::default(),
        finish_reason: Some(reason),
    };
    frame(&[choice], None)
}

pub(crate) fn usage(usage: Usage) -> serde_json::Result<String> {
    frame(&[], Some(usage))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_events_are_those_of_the_chat_protocol() {
        let head = r#"data: {"id":"chatcmpl_bench","model":"bench-local","created":0,"object":"chat.completion.chunk","choices":"#;
        let choice = |delta: &str, reason: &str| {
            format!(r#"{head}[{{"index":0,"delta":{delta},"finish_reason":{reason}}}]}}"#) + "\n\n"
        };
        assert_eq!(
            part(Delta::assistant()).unwrap(),
            choice(r#"{"role":"assistant"}"#, "null")
        );
        assert_eq!(
            part(Delta::text("Hi")).unwrap(),
            choice(r#"{"content":"Hi"}"#, "null")
        );
        assert_eq!(
            part(Delta::call("a", "py3", "{}")).unwrap(),
            choice(
                r#"{"tool_calls":[{"index":0,"id":"a","type":"function","function":{"name":"py3","arguments":"{}"}}]}"#,
                "null"
            )
        );
        assert_eq!(
            finish(Finish::ToolCalls).unwrap(),
            choice("{}", r#""tool_calls""#)
        );
        let used = Usage {
            prompt_tokens: 1,
            completion_tokens: 2,
            total_tokens: 3,
        };
        assert_eq!(
            usage(used).unwrap(),
            format!(
                r#"{head}[],"usage":{{"prompt_tokens":1,"completion_tokens":2,"total_tokens":3}}}}"#
            ) + "\n\n"
        );
        assert!(MODELS.contains(MODEL));
    }
}
