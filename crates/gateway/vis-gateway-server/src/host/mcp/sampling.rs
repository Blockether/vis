//! Sampling of MCP: in the middle of a call, a server asks the model of the
//! calling turn for one answer. The person of the session sees the request
//! first and allows or refuses it; nothing goes to a model without that. Vis
//! sends text only: it declares no tools and no context for sampling.

use serde_json::{Value, json};
use std::{future::poll_fn, rc::Rc, sync::Arc};
use vis_engine::driver::{CallRequest, Provider, ProviderFrame, Run};
use vis_llm_providers::canonical::{CanonicalRequest, Content, FinishReason, Message, Role, Route};

/// How much of one message the person sees.
const SHOWN_CHARS: usize = 2000;

/// The model of the calling turn.
pub(in crate::host) struct Model {
    pub provider: Rc<dyn Provider>,
    pub route: Option<Route>,
    pub run: Run,
}

/// The text of one `sampling/createMessage` request.
pub(super) struct Request {
    system: String,
    turns: Vec<(&'static str, String)>,
}

impl Request {
    pub(super) fn of(params: &Value) -> Self {
        let system = params
            .get("systemPrompt")
            .and_then(Value::as_str)
            .unwrap_or_default()
            .trim()
            .to_owned();
        let turns = params
            .get("messages")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .map(|message| {
                let speaker = if message.get("role").and_then(Value::as_str) == Some("assistant") {
                    "Assistant"
                } else {
                    "User"
                };
                (speaker, text_of(message.get("content")))
            })
            .collect();
        Self { system, turns }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.turns.is_empty()
    }

    /// The View that asks the person to allow the request.
    pub(super) fn view(&self, server: &str) -> Value {
        let mut nodes = Vec::new();
        if !self.system.is_empty() {
            nodes.push(json!({"id":"system","type":"paragraph","text":format!("System: {}", shown(&self.system))}));
        }
        for (index, (speaker, text)) in self.turns.iter().enumerate() {
            nodes.push(json!({"id":format!("message-{index}"),"type":"paragraph","text":format!("{speaker}: {}", shown(text))}));
        }
        json!({"title":format!("MCP server {server} asks the model for an answer"),
            "submit_label":"Allow","cancel_label":"Decline","nodes":nodes})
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

/// The text of the `content` of one message: one block or a list of blocks. A
/// block that is not text is named, because the model does not get it.
fn text_of(content: Option<&Value>) -> String {
    let blocks = match content {
        Some(Value::Array(blocks)) => blocks.iter().collect(),
        Some(block) => vec![block],
        None => Vec::new(),
    };
    blocks
        .into_iter()
        .map(|block| {
            let kind = block
                .get("type")
                .and_then(Value::as_str)
                .unwrap_or_default();
            if kind == "text" {
                block
                    .get("text")
                    .and_then(Value::as_str)
                    .unwrap_or_default()
                    .to_owned()
            } else {
                format!("[{kind} content left out]")
            }
        })
        .collect::<Vec<_>>()
        .join("\n")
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
    pub(super) async fn answer(&self, request: &Request) -> Option<Value> {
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
            reasoning_default: Value::Null,
            standing_context: None,
            extra_body: None,
            turn_features: None,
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
        let stop = if reply.finish == Some(FinishReason::MaxTokens) {
            "maxTokens"
        } else {
            "endTurn"
        };
        let model = reply
            .route
            .or_else(|| self.route.clone())
            .map_or_else(|| "vis".to_owned(), |route| route.model);
        Some(json!({"role":"assistant",
            "content":{"type":"text","text":text},
            "model":model,"stopReason":stop}))
    }
}

fn text_message(role: Role, text: String) -> Message {
    Message::new(role, vec![Content::Text { text }.into()])
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{
        cell::RefCell,
        pin::Pin,
        task::{Context, Poll},
    };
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
    struct Fake(RefCell<Vec<CallRequest>>, Option<FinishReason>);
    impl Provider for Fake {
        fn request(
            &self,
            request: CallRequest,
        ) -> vis_llm_providers::ports::LocalFuture<
            '_,
            Result<Pin<Box<dyn ProviderStream>>, StreamFailure>,
        > {
            self.0.borrow_mut().push(request);
            let reply = FinalResponse {
                parts: vec![
                    Content::Text {
                        text: "Hello".into(),
                    }
                    .into(),
                ],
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
        let view = request.view("files");
        assert_eq!(
            view["title"],
            "MCP server files asks the model for an answer"
        );
        assert_eq!(view["submit_label"], "Allow");
        assert_eq!(view["nodes"][0]["text"], "System: Be short.");
        assert_eq!(
            view["nodes"][2]["text"],
            "Assistant: Yes?\n[image content left out]"
        );
        let provider = Rc::new(Fake::default());
        let model = |provider: &Rc<Fake>| Model {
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
        };
        let answer = vis_gateway_core::testing::ready(model(&provider).answer(&request)).unwrap();
        assert_eq!(
            answer,
            json!({"role":"assistant","content":{"type":"text","text":"Hello"},"model":"small","stopReason":"endTurn"})
        );
        let cut = Rc::new(Fake(RefCell::default(), Some(FinishReason::MaxTokens)));
        let answer = vis_gateway_core::testing::ready(model(&cut).answer(&request)).unwrap();
        assert_eq!(answer["stopReason"], "maxTokens");
        let sent = provider.0.borrow();
        let messages = &sent[0].request.messages;
        assert_eq!(messages[0].role, Role::System);
        assert_eq!(
            messages[1].parts.first().map(|part| &part.content),
            Some(&Content::Text {
                text: "User: Hi\n\nAssistant: Yes?\n[image content left out]".into()
            })
        );
        assert!(sent[0].request.tools.is_empty());
        assert_eq!(shown(&"a".repeat(2001)).len(), 2004);
    }
}
