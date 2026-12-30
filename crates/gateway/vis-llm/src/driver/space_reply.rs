//! The only native tool a public Space question can offer. No host capabilities.
use serde::Serialize;
use vis_llm_providers::canonical::{CanonicalRequest, ToolChoice, ToolDefinition};

pub use vis_llm_providers::codec::SPACE_REPLY;

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Object<T> {
    r#type: &'static str,
    properties: T,
    required: &'static [&'static str],
    additional_properties: bool,
}
#[derive(Serialize)]
struct Text {
    r#type: &'static str,
}
#[derive(Serialize)]
struct Document {
    name: Text,
    text: Text,
}
#[derive(Serialize)]
struct Files {
    r#type: &'static str,
    items: Object<Document>,
}
#[derive(Serialize)]
struct Reply {
    text: Text,
    files: Files,
}

/// The host, never the model, binds the recipient and the original question.
#[must_use]
pub fn space_reply_tool() -> Option<ToolDefinition> {
    const TEXT: Text = Text { r#type: "string" };
    let schema = Object {
        r#type: "object",
        properties: Reply {
            text: TEXT,
            files: Files {
                r#type: "array",
                items: Object {
                    r#type: "object",
                    properties: Document {
                        name: TEXT,
                        text: TEXT,
                    },
                    required: &["name", "text"],
                    additional_properties: false,
                },
            },
        },
        required: &[],
        additional_properties: false,
    };
    Some(ToolDefinition {
        name: SPACE_REPLY.into(),
        description: Some("Reply to the original Space question. Put the public answer in text. Only for new documents, supply files with distinct .txt names and UTF-8 text. Supply text, files, or both.".into()),
        schema: serde_json::to_value(schema).ok()?,
    })
}

pub(super) fn restrict(request: &mut CanonicalRequest) {
    if matches!(request.tools.as_ref(), [only] if Some(only) == space_reply_tool().as_ref()) {
        request.tool_choice = ToolChoice::Auto;
    } else {
        request.tools = Default::default();
        request.tool_choice = ToolChoice::None;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn accepts_the_exact_reply_tool_alone() {
        let tool = space_reply_tool().unwrap();
        let mut other = tool.clone();
        other.schema = serde_json::Value::Null;
        for tools in [vec![], vec![other], vec![tool.clone(), tool.clone()]] {
            let mut request = CanonicalRequest {
                tools: tools.into(),
                ..Default::default()
            };
            restrict(&mut request);
            assert!(request.tools.is_empty());
            assert_eq!(request.tool_choice, ToolChoice::None);
        }
        let mut request = CanonicalRequest {
            tools: vec![tool.clone()].into(),
            ..Default::default()
        };
        restrict(&mut request);
        assert_eq!(request.tools.as_ref(), &[tool]);
        assert_eq!(request.tool_choice, ToolChoice::Auto);
    }
}
