//! The last mask before a request leaves for a provider. Requests and tool output are
//! masked when they arrive; this pass also covers text that took another way, such as
//! a value stored after it reached the transcript, a session title or an MCP sampling
//! request. Markers stay as they are.

use std::pin::Pin;
use std::sync::{Arc, Weak};
use std::task::{Context, Poll};

use serde_json::Value;
use vis_engine::driver::{CallRequest, InputObserver, Provider, ProviderFrame, ProviderStream};
use vis_engine::provider_failure::Failure;
use vis_gateway_core::Gateway;
use vis_gateway_core::secrets::{Origin, SecretRow, Secrets};
use vis_llm_providers::canonical::{CanonicalRequest, Content, StreamEvent, StreamFailure};
use vis_llm_providers::ports::BoxFuture;

/// A provider whose requests are masked with the secrets of one session.
pub(crate) struct Guarded {
    inner: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: String,
    sampling: bool,
}

/// `provider`, masked with the secrets of `sid`.
pub(crate) fn guarded(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
) -> Arc<dyn Provider> {
    wrap(provider, gateway, sid, false)
}

/// The server supplies all text of a sampling request, including the system prompt.
pub(crate) fn sampling(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
) -> Arc<dyn Provider> {
    wrap(provider, gateway, sid, true)
}

fn wrap(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
    sampling: bool,
) -> Arc<dyn Provider> {
    Arc::new(Guarded {
        sampling,
        inner: provider,
        gateway,
        sid: sid.to_owned(),
    })
}

impl Provider for Guarded {
    fn request(
        &self,
        mut call: CallRequest,
    ) -> BoxFuture<'_, Result<std::pin::Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        Box::pin(async move {
            let gw = self
                .gateway
                .upgrade()
                .ok_or_else(vis_injection_guard::unavailable)?;
            if gw.secrets_redact() {
                mask(&gw, &self.sid, &mut call).await;
            }
            call.inspect(gw.services().turns.as_ref(), &self.sid, self.sampling)
                .await?;
            self.inner.request(call).await
        })
    }
}

/// A provider of the gateway owner that a member uses. Its messages can name the
/// account, so only their kind goes on.
struct Private(Arc<dyn Provider>);

pub(crate) fn private(provider: Arc<dyn Provider>) -> Arc<dyn Provider> {
    Arc::new(Private(provider))
}

const FAILED: &str = "The model provider refused or lost the request.";

type Stream = Pin<Box<dyn ProviderStream>>;

impl Provider for Private {
    fn request(&self, call: CallRequest) -> BoxFuture<'_, Result<Stream, StreamFailure>> {
        Box::pin(async move {
            let source = match self.0.request(call).await {
                Ok(stream) => Quiet::Open(stream),
                Err(failure) => Quiet::Failed(Some(failure)),
            };
            Ok(Box::pin(source) as Stream)
        })
    }
}

enum Quiet {
    Open(Stream),
    Failed(Option<StreamFailure>),
}

impl ProviderStream for Quiet {
    fn observe_input(self: Pin<&mut Self>, observer: InputObserver) {
        if let Self::Open(stream) = self.get_mut() {
            stream.as_mut().observe_input(observer);
        }
    }

    fn poll_frame(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        let frame = match self.get_mut() {
            Self::Open(stream) => std::task::ready!(stream.as_mut().poll_frame(cx)),
            Self::Failed(failure) => failure.take().map(ProviderFrame::Failure),
        };
        Poll::Ready(frame.map(quiet))
    }
}

fn quiet(frame: ProviderFrame) -> ProviderFrame {
    let hide = |mut failure: Box<Failure>| {
        glog!("A provider failed for a member: {}", failure.stream.message);
        failure.stream.message = FAILED.into();
        failure.classification.request_id = None;
        failure.classification.error_type = None;
        failure.classification.filter = None;
        ProviderFrame::Classified(failure)
    };
    match frame {
        // The message still decides the kind of the failure.
        ProviderFrame::Failure(failure) | ProviderFrame::Event(StreamEvent::Error { failure }) => {
            let now = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_or(0, |time| time.as_millis() as u64);
            hide(Box::new(Failure::from_stream(failure, now)))
        }
        ProviderFrame::Classified(failure) => hide(failure),
        ProviderFrame::Retry(mut retry) => {
            retry.message = FAILED.into();
            ProviderFrame::Retry(retry)
        }
        ProviderFrame::Reply(mut reply) => {
            reply.continuation.routing_trace.clear();
            ProviderFrame::Reply(reply)
        }
        ProviderFrame::Event(_) | ProviderFrame::Cache(_) => frame,
    }
}

/// Mask `call` in place. New secrets are stored after the call leaves.
async fn mask(gw: &Arc<Gateway>, sid: &str, call: &mut CallRequest) {
    let now = i64::try_from(gw.ports().clock.wall_ms()).unwrap_or(i64::MAX);
    let loaded = gw.with_secrets(sid, |secrets| mask_call(secrets, sid, call, now));
    // When the store fails, mask with what this gateway holds.
    let found = loaded
        .await
        .unwrap_or_else(|_| mask_call(&mut gw.secrets().lock(), sid, call, now));
    announce(gw, sid, found);
}

/// Look at the jail and mask under one lock, so that a reset of the secrets between
/// them cannot let a value out. Return the new secrets.
fn mask_call(secrets: &mut Secrets, sid: &str, call: &mut CallRequest, now: i64) -> Vec<SecretRow> {
    let mut found = Vec::new();
    // Without the jail nothing is masked.
    if !secrets.is_jailed(sid) {
        return found;
    }
    let mut guard = |text: &str| {
        let masked = secrets.guard(sid, text, now);
        found.extend(masked.found);
        (masked.text != text).then_some(masked.text)
    };
    if let Some(request) = guard_request(&mut guard, &call.request) {
        call.replace_request(Arc::new(request));
    }
    if let Some(text) = call.standing_context.as_deref().and_then(&mut guard) {
        call.standing_context = Some(text);
    }
    found
}

fn announce(gw: &Arc<Gateway>, sid: &str, found: Vec<SecretRow>) {
    if found.is_empty() {
        return;
    }
    let weak = Arc::downgrade(gw);
    let sid = sid.to_owned();
    gw.ports().spawner.spawn(Box::pin(async move {
        if let Some(gw) = weak.upgrade() {
            // The value is masked already; a failed write only loses the notice.
            gw.secrets_announce(&sid, found, Origin::Tool).await.ok();
        }
    }));
}

/// A masked copy of `request`, or `None` when nothing changed. Signed thinking stays:
/// a change would break its signature, and the model wrote it from masked text.
fn guard_request(
    guard: &mut impl FnMut(&str) -> Option<String>,
    request: &CanonicalRequest,
) -> Option<CanonicalRequest> {
    let mut out: Option<CanonicalRequest> = None;
    for (m, message) in request.messages.iter().enumerate() {
        for (p, part) in message.parts.iter().enumerate() {
            let Some(content) = guard_content(guard, &part.content) else {
                continue;
            };
            let copy = out.get_or_insert_with(|| request.clone());
            // Only a changed message pays for its own copy of the parts.
            if let Some(part) = copy.messages.get_mut(m).and_then(|m| m.parts.get_mut(p)) {
                part.content = content;
            }
        }
    }
    out
}

fn guard_content(
    guard: &mut impl FnMut(&str) -> Option<String>,
    content: &Content,
) -> Option<Content> {
    match content {
        Content::Text { text } => guard(text).map(|text| Content::Text { text }),
        Content::ToolResult { id, text, is_error } => guard(text).map(|text| Content::ToolResult {
            id: id.clone(),
            text,
            is_error: *is_error,
        }),
        Content::ToolCall(call) => {
            let mut input = call.input.clone();
            guard_value(guard, &mut input).then(|| {
                let mut call = call.clone();
                call.input = input;
                Content::ToolCall(call)
            })
        }
        Content::Image { .. }
        | Content::Video { .. }
        | Content::Audio { .. }
        | Content::Document { .. }
        | Content::Thinking { .. } => None,
    }
}

/// Mask each string of `value`; whether one changed.
fn guard_value(guard: &mut impl FnMut(&str) -> Option<String>, value: &mut Value) -> bool {
    match value {
        Value::String(text) => guard(text).map(|masked| *text = masked).is_some(),
        Value::Array(items) => items
            .iter_mut()
            .fold(false, |any, item| guard_value(guard, item) | any),
        Value::Object(fields) => fields
            .values_mut()
            .fold(false, |any, item| guard_value(guard, item) | any),
        Value::Null | Value::Bool(_) | Value::Number(_) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::guard_request;
    use serde_json::json;
    use vis_llm_providers::canonical::{CanonicalRequest, Content, Message, Role, ToolCall};

    #[test]
    fn masks_text_results_and_call_arguments_only_where_they_change() {
        let request = CanonicalRequest {
            messages: vec![
                Message::new(
                    Role::User,
                    vec![
                        Content::Text {
                            text: "pw hunter2-long".into(),
                        }
                        .into(),
                    ],
                ),
                Message::new(
                    Role::User,
                    vec![
                        Content::Text {
                            text: "clean".into(),
                        }
                        .into(),
                    ],
                ),
                Message::new(
                    Role::Assistant,
                    vec![
                        Content::ToolCall(ToolCall {
                            id: "c".into(),
                            name: "bash".into(),
                            input: json!({"command": ["echo hunter2-long"]}),
                        })
                        .into(),
                    ],
                ),
            ],
            ..CanonicalRequest::default()
        };
        let mut guard = |text: &str| {
            text.contains("hunter2-long")
                .then(|| text.replace("hunter2-long", "[secret:PW]"))
        };
        let out = guard_request(&mut guard, &request).expect("a change");
        let text = format!("{:?}", out.messages);
        assert!(
            text.contains("pw [secret:PW]") && text.contains("echo [secret:PW]"),
            "{text}"
        );
        assert!(!text.contains("hunter2-long"), "{text}");
        assert!(std::ptr::eq(
            &**request.messages[1].parts,
            &**out.messages[1].parts
        ));
        let mut none = |_: &str| None;
        assert!(guard_request(&mut none, &request).is_none());
    }
}
