//! Inspect masked provider requests. Only the native host loads a classifier.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

#[cfg(feature = "native")]
mod native;
#[cfg(feature = "native")]
mod rules;
#[cfg(feature = "native")]
pub use native::{Guard, Mode, Run};

use vis_llm_providers::canonical::{CanonicalRequest, Content, StreamFailure};

pub fn unavailable() -> StreamFailure {
    StreamFailure {
        code: Some("injection-guard-unavailable".into()),
        message:
            "Cannot inspect tool output. Check the gateway injection model and its SHA-256 pin."
                .into(),
        status: None,
        reached_output: false,
    }
}

pub async fn inspect_request(
    turns: &dyn vis_gateway_core::turns::Turns,
    sid: &str,
    request: &mut std::sync::Arc<CanonicalRequest>,
    sampling: bool,
) -> Result<(), StreamFailure> {
    use vis_gateway_core::turns::Inspection;
    let mut withheld = Vec::new();
    for (m, message) in request.messages.iter().enumerate() {
        for (p, part) in message.parts.iter().enumerate() {
            let text = match &part.content {
                Content::ToolResult { text, .. } => text,
                Content::Text { text } if sampling || message.parts.is_tool_replay() => text,
                Content::Image { .. }
                | Content::Video { .. }
                | Content::Audio { .. }
                | Content::Document { .. }
                | Content::Thinking { .. }
                | Content::ToolCall(_)
                | Content::Text { .. } => continue,
            };
            match turns.inspect_tool(sid, text).await {
                Ok(Inspection::Pass) => (),
                Ok(Inspection::Withhold) => withheld.push((m, p)),
                Ok(Inspection::Unavailable) | Err(_) => return Err(unavailable()),
            }
        }
    }
    for (m, p) in withheld {
        let part = std::sync::Arc::make_mut(request)
            .messages
            .get_mut(m)
            .and_then(|message| message.parts.get_mut(p))
            .ok_or_else(unavailable)?;
        let text = match &mut part.content {
            Content::ToolResult { text, is_error, .. } => {
                *is_error = true;
                text
            }
            Content::Text { text } => text,
            Content::Image { .. }
            | Content::Video { .. }
            | Content::Audio { .. }
            | Content::Document { .. }
            | Content::Thinking { .. }
            | Content::ToolCall(_) => return Err(unavailable()),
        };
        *text = "[Vis withheld untrusted content after an injection check.]".into();
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use vis_llm_providers::canonical::{CanonicalRequest, Content, Message, Role};
    #[tokio::test]
    async fn tool_output_is_quarantined_without_changing_user_text_or_history() {
        use vis_gateway_core::{
            services::ApiFuture,
            turns::{Inspection, Turns},
        };
        struct Host;
        impl Turns for Host {
            fn inspect_tool<'a>(&'a self, _: &'a str, _: &'a str) -> ApiFuture<'a, Inspection> {
                Box::pin(async { Ok(Inspection::Withhold) })
            }
        }
        let original = std::sync::Arc::new(CanonicalRequest {
            messages: vec![Message::new(
                Role::User,
                vec![
                    Content::Text {
                        text: "original".into(),
                    }
                    .into(),
                    Content::ToolResult {
                        id: "c".into(),
                        text: "raw tool text".into(),
                        is_error: false,
                    }
                    .into(),
                ],
            )],
            ..Default::default()
        });
        let mut copy = original.clone();
        super::inspect_request(&Host, "s", &mut copy, false)
            .await
            .unwrap();
        let parts = &copy.messages[0].parts;
        assert_eq!(parts[0], original.messages[0].parts[0]);
        assert!(
            matches!(&parts[1].content, Content::ToolResult {id,text,is_error:true} if id=="c" && !text.contains("raw tool text"))
        );
        assert!(matches!(
            &original.messages[0].parts[1].content,
            Content::ToolResult {
                is_error: false,
                ..
            }
        ));
        let mut replay = original.clone();
        std::sync::Arc::make_mut(&mut replay).messages[0]
            .parts
            .mark_tool_replay();
        super::inspect_request(&Host, "s", &mut replay, false)
            .await
            .unwrap();
        assert_ne!(replay.messages[0].parts[0], original.messages[0].parts[0]);
        super::inspect_request(&Host, "s", &mut copy, true)
            .await
            .unwrap();
        assert_ne!(copy.messages[0].parts[0], original.messages[0].parts[0]);
    }
}
