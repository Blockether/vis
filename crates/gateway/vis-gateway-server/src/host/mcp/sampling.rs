//! Sampling of MCP: in the middle of a call, a server asks the model of the
//! calling turn for one answer. The person of the session sees the request
//! first and allows or refuses it; nothing goes to a model without that. Vis
//! sends text only: it declares no tools and no context for sampling.

use super::{blocks::Message as Asking, form::Paragraph};
use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, future::poll_fn, sync::Arc};
use vis_contract::{
    foreign::{self, rows, text},
    turns::TurnFeatures,
};
use vis_engine::driver::{CallRequest, Provider, ProviderFrame, Run};
use vis_gateway_core::{mcp::Sampled, views::FormOpening};
use vis_llm_providers::canonical::{CanonicalRequest, Content, FinishReason, Message, Role, Route};

/// How much of one message the person sees.
const SHOWN_CHARS: usize = 2000;

/// The model of the calling turn.
pub(in crate::host) struct Model {
    pub provider: Arc<dyn Provider>,
    pub route: Option<Route>,
    pub run: Run,
    /// The thinking level of the turn.
    pub reasoning_default: Option<String>,
    pub turn_features: Option<TurnFeatures>,
}

/// The parameters of `sampling/createMessage`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Params<'a> {
    #[serde(borrow, deserialize_with = "text")]
    system_prompt: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "rows")]
    messages: Vec<Asking<'a>>,
}

/// The text of one `sampling/createMessage` request.
pub(super) struct Request {
    system: String,
    turns: Vec<(&'static str, String)>,
}

impl Request {
    pub(super) fn of(params: &Value) -> Self {
        let params: Params<'_> = foreign::view(params);
        let turns = params.messages.iter().map(|message| {
            let speaker = if message.role == "assistant" {
                "Assistant"
            } else {
                "User"
            };
            (speaker, text_of(message))
        });
        Self {
            turns: turns.collect(),
            system: params.system_prompt.trim().to_owned(),
        }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.turns.is_empty()
    }

    /// The form that asks the person to allow the request.
    pub(super) fn form(&self, server: &str) -> FormOpening {
        let system = (!self.system.is_empty())
            .then(|| Paragraph::new("system", format!("System: {}", shown(&self.system))));
        let turns = self.turns.iter().enumerate();
        let turns = turns.map(|(index, (speaker, text))| {
            let text = format!("{speaker}: {}", shown(text));
            Paragraph::new(format!("message-{index}"), text)
        });
        let title = format!("MCP server {server} asks the model for an answer");
        FormOpening::new(title, system.into_iter().chain(turns)).labels("Allow", "Decline")
    }

    /// The one prompt: the text of a single message, else the labelled conversation.
    fn prompt(&self) -> String {
        match self.turns.as_slice() {
            [(_, text)] => text.clone(),
            turns => turns
                .iter()
                .map(|(speaker, text)| format!("{speaker}: {text}"))
                .collect::<Vec<_>>()
                .join("\n\n"),
        }
    }
}

/// The text of one message. A block that is not text is named, because the model does
/// not get it.
fn text_of(message: &Asking<'_>) -> String {
    let blocks = message.content.iter().map(|block| {
        if block.kind == "text" {
            block.text.clone()
        } else {
            format!("[{} content left out]", block.kind).into()
        }
    });
    blocks.collect::<Vec<Cow<'_, str>>>().join("\n")
}

fn shown(text: &str) -> String {
    let text = text.trim();
    match text.char_indices().nth(SHOWN_CHARS) {
        Some((end, _)) => format!("{} ...", text.get(..end).unwrap_or(text)),
        None => text.to_owned(),
    }
}

impl Model {
    /// The result of `sampling/createMessage`, or `None` when the model gives
    /// no answer.
    pub(super) async fn answer(&self, request: &Request) -> Option<Sampled> {
        let mut messages = Vec::new();
        if !request.system.is_empty() {
            messages.push(text_message(Role::System, request.system.clone()));
        }
        messages.push(text_message(Role::User, request.prompt()));
        let call = CallRequest {
            run: self.run.clone(),
            iteration: 0,
            route: self.route.clone(),
            attempt: 0,
            request: Arc::new(CanonicalRequest {
                messages,
                stream: true,
                ..CanonicalRequest::default()
            }),
            reasoning_default: self.reasoning_default.clone(),
            standing_context: None,
            extra_body: None,
            turn_features: self.turn_features.clone(),
            cache: None,
            history: None,
        };
        let mut stream = self.provider.request(call).await.ok()?;
        let reply = loop {
            match poll_fn(|cx| stream.as_mut().poll_frame(cx)).await? {
                ProviderFrame::Reply(reply) => break reply,
                ProviderFrame::Failure(_) | ProviderFrame::Classified(_) => return None,
                ProviderFrame::Event(_) | ProviderFrame::Cache(_) | ProviderFrame::Retry(_) => {}
            }
        };
        let text: String = reply
            .parts
            .iter()
            .filter_map(|part| {
                if let Content::Text { text } = &part.content {
                    Some(text.as_str())
                } else {
                    None
                }
            })
            .collect();
        let is_cut = reply.finish == Some(FinishReason::MaxTokens);
        let model = reply
            .route
            .or_else(|| self.route.clone())
            .map_or_else(|| "vis".to_owned(), |route| route.model);
        Some(Sampled::new(model, text, is_cut))
    }
}

fn text_message(role: Role, text: String) -> Message {
    Message::new(role, vec![Content::Text { text }.into()])
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::{
        pin::Pin,
        task::{Context, Poll},
    };
    use vis_codec::lock::Lock;
    use vis_engine::driver::ProviderStream;
    use vis_llm_providers::canonical::{FinalResponse, StreamFailure};

    struct Reply(Option<ProviderFrame>);
    impl ProviderStream for Reply {
        fn poll_frame(
            mut self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<ProviderFrame>> {
            Poll::Ready(self.0.take())
        }
    }

    #[derive(Default)]
    struct Fake(Lock<Vec<CallRequest>>, Option<FinishReason>);
    impl Provider for Fake {
        fn request(
            &self,
            request: CallRequest,
        ) -> vis_llm_providers::ports::BoxFuture<
            '_,
            Result<Pin<Box<dyn ProviderStream>>, StreamFailure>,
        > {
            self.0.lock().push(request);
            let reply = FinalResponse {
                parts: vec![
                    Content::Text {
                        text: "Hello".into(),
                    }
                    .into(),
                ]
                .into(),
                finish: self.1.clone(),
                ..FinalResponse::default()
            };
            Box::pin(async move {
                Ok(Box::pin(Reply(Some(ProviderFrame::Reply(Box::new(reply)))))
                    as Pin<Box<dyn ProviderStream>>)
            })
        }
    }

    #[test]
    fn the_model_of_the_turn_answers_a_request_as_text() {
        let params = json!({"systemPrompt":" Be short. ","messages":[
            {"role":"user","content":{"type":"text","text":"Hi"}},
            {"role":"assistant","content":[{"type":"text","text":"Yes?"},{"type":"image","data":"x"}]}
        ]});
        let request = Request::of(&params);
        assert_eq!(
            request.form("files"),
            FormOpening::read(json!({
                "title": "MCP server files asks the model for an answer",
                "submit_label": "Allow", "cancel_label": "Decline",
                "nodes": [
                    {"id":"system","type":"paragraph","text":"System: Be short."},
                    {"id":"message-0","type":"paragraph","text":"User: Hi"},
                    {"id":"message-1","type":"paragraph",
                     "text":"Assistant: Yes?\n[image content left out]"},
                ],
            }))
        );
        let provider = Arc::new(Fake::default());
        let model = |provider: &Arc<Fake>| Model {
            provider: provider.clone(),
            route: Some(Route {
                provider: "local".into(),
                model: "small".into(),
            }),
            run: Run {
                session_id: "s".into(),
                turn_id: "t".into(),
                run_id: "r".into(),
            },
            reasoning_default: Some("deep".into()),
            turn_features: Some(TurnFeatures {
                provider_fallback: Some(false),
                ..TurnFeatures::default()
            }),
        };
        let answer = vis_gateway_core::testing::ready(model(&provider).answer(&request)).unwrap();
        assert_eq!(
            json!(answer),
            json!({"role":"assistant","content":{"type":"text","text":"Hello"},"model":"small","stopReason":"endTurn"})
        );
        let cut = Arc::new(Fake(Lock::default(), Some(FinishReason::MaxTokens)));
        let answer = vis_gateway_core::testing::ready(model(&cut).answer(&request)).unwrap();
        assert_eq!(json!(answer)["stopReason"], "maxTokens");
        let sent = provider.0.lock();
        let messages = &sent[0].request.messages;
        assert_eq!(messages[0].role, Role::System);
        assert_eq!(
            messages[1].parts.first().map(|part| &part.content),
            Some(&Content::Text {
                text: "User: Hi\n\nAssistant: Yes?\n[image content left out]".into()
            })
        );
        assert!(sent[0].request.tools.is_empty());
        assert_eq!(sent[0].reasoning_default.as_deref(), Some("deep"));
        assert_eq!(sent[0].features().provider_fallback, Some(false));
        assert_eq!(shown(&"a".repeat(2001)).len(), 2004);
    }
}
