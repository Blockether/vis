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

use vis_llm_providers::canonical::{CanonicalRequest, Check, Content, FailureCode, StreamFailure};

pub fn unavailable() -> StreamFailure {
    StreamFailure {
        code: Some(FailureCode::InjectionGuardUnavailable.into()),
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
    // Sampling reads more texts than a turn.
    let run = turns.inspecting_run(sid).filter(|_| !sampling);
    for (m, message) in request.messages.iter().enumerate() {
        if run.is_some_and(|run| message.parts.has_passed(Check::Injection, run)) {
            continue;
        }
        let before = withheld.len();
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
        if let Some(run) = run.filter(|_| withheld.len() == before) {
            message.parts.pass(Check::Injection, run);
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
    use std::{
        num::NonZeroU64,
        sync::atomic::{AtomicU64, Ordering},
    };
    use vis_llm_providers::canonical::{CanonicalRequest, Content, Message, Role};

    /// Each step sends the whole history again.
    #[tokio::test]
    async fn a_run_inspects_each_tool_output_once_until_its_message_changes() {
        use vis_gateway_core::{
            services::ApiFuture,
            turns::{Inspection, Turns},
        };
        #[derive(Default)]
        struct Host {
            run: AtomicU64,
            texts: AtomicU64,
        }
        impl Turns for Host {
            fn inspect_tool<'a>(&'a self, _: &'a str, text: &'a str) -> ApiFuture<'a, Inspection> {
                self.texts.fetch_add(1, Ordering::Relaxed);
                let is_bad = text == "bad";
                Box::pin(async move {
                    Ok(if is_bad {
                        Inspection::Withhold
                    } else {
                        Inspection::Pass
                    })
                })
            }
            fn inspecting_run(&self, _: &str) -> Option<NonZeroU64> {
                NonZeroU64::new(self.run.load(Ordering::Relaxed))
            }
        }
        let output = |text: &str| {
            let text = Content::Text { text: text.into() };
            let mut message = Message::new(Role::User, vec![text.into()]);
            message.parts.mark_tool_replay();
            message
        };
        let host = Host::default();
        let mut request = CanonicalRequest {
            messages: vec![output("good"), output("bad"), output("good too")],
            ..Default::default()
        };
        let read = async |request: &CanonicalRequest, run: u64, sampling: bool| {
            host.run.store(run, Ordering::Relaxed);
            let mut copy = std::sync::Arc::new(request.clone());
            super::inspect_request(&host, "s", &mut copy, sampling)
                .await
                .unwrap();
            assert!(!format!("{:?}", copy.messages).contains("bad"));
            host.texts.swap(0, Ordering::Relaxed)
        };
        // No run has a number: nothing is remembered.
        assert_eq!(read(&request, 0, false).await, 3);
        assert_eq!(read(&request, 1, false).await, 3);
        // A withheld text stays in the history, so it is withheld again.
        assert_eq!(read(&request, 1, false).await, 1);
        assert_eq!(read(&request, 1, true).await, 3);
        assert_eq!(read(&request, 2, false).await, 3);
        request.messages[0].parts[0].cache = None;
        assert_eq!(read(&request, 2, false).await, 2);
        // The mark decides which texts are read.
        request.messages[2].parts.mark_tool_replay();
        assert_eq!(read(&request, 2, false).await, 2);
    }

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
