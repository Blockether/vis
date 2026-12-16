//! The last mask before a request leaves for a provider. Requests and tool output are
//! masked when they arrive; this pass also covers text that took another way, such as
//! a value stored after it reached the transcript, a session title or an MCP sampling
//! request. Markers stay as they are.

use std::rc::{Rc, Weak};

use serde_json::Value;
use vis_engine::driver::{CallRequest, Provider, ProviderStream};
use vis_gateway_core::Gateway;
use vis_gateway_core::secrets::{Origin, SecretRow};
use vis_llm_providers::canonical::{CanonicalRequest, Content, StreamFailure};
use vis_llm_providers::ports::LocalFuture;

/// A provider whose requests are masked with the secrets of one session.
pub(crate) struct Guarded {
    inner: Rc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: String,
    sampling: bool,
}

/// `provider`, masked with the secrets of `sid`.
pub(crate) fn guarded(
    provider: Rc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
) -> Rc<dyn Provider> {
    wrap(provider, gateway, sid, false)
}

/// The server supplies all text of a sampling request, including the system prompt.
pub(crate) fn sampling(
    provider: Rc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
) -> Rc<dyn Provider> {
    wrap(provider, gateway, sid, true)
}

fn wrap(
    provider: Rc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
    sampling: bool,
) -> Rc<dyn Provider> {
    Rc::new(Guarded {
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
    ) -> LocalFuture<'_, Result<std::pin::Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        Box::pin(async move {
            let gw = self
                .gateway
                .upgrade()
                .ok_or_else(vis_injection_guard::unavailable)?;
            let redact = gw.secrets_redact();
            if redact {
                gw.secrets_load(&self.sid).await.ok();
            }
            call.guard(
                gw.services().turns.as_ref(),
                &self.sid,
                self.sampling,
                |call| guard_call(&gw, &self.sid, call, redact),
            )
            .await?;
            self.inner.request(call).await
        })
    }
}

/// Mask `call` in place. New secrets are stored after the call leaves.
fn guard_call(gw: &Rc<Gateway>, sid: &str, call: &mut CallRequest, redact: bool) {
    // Without the jail nothing is masked.
    if !redact || !gw.secrets().borrow().is_jailed(sid) {
        return;
    }
    let now = i64::try_from(gw.ports().clock.wall_ms()).unwrap_or(i64::MAX);
    let mut found = Vec::new();
    {
        let mut secrets = gw.secrets().borrow_mut();
        let mut guard = |text: &str| {
            let masked = secrets.guard(sid, text, now);
            found.extend(masked.found);
            (masked.text != text).then_some(masked.text)
        };
        if let Some(request) = guard_request(&mut guard, &call.request) {
            call.request = std::sync::Arc::new(request);
        }
        if let Some(text) = call.standing_context.as_deref().and_then(&mut guard) {
            call.standing_context = Some(text);
        }
    }
    announce(gw, sid, found);
}

fn announce(gw: &Rc<Gateway>, sid: &str, found: Vec<SecretRow>) {
    if found.is_empty() {
        return;
    }
    let weak = Rc::downgrade(gw);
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
