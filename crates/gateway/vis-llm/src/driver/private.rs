//! A single private call uses one gateway route and fresh transient state.
//! No shared image descriptions, thread cursors, warm tasks or traffic journal.
use super::*;

use vis_llm_providers::ports::{HttpResponse, PortError};

fn safe_input(input: &Value, clean: &impl Fn(&str) -> bool) -> bool {
    match input {
        Value::String(s) => clean(s),
        Value::Object(map) => map.iter().all(|(k, v)| clean(k) && safe_input(v, clean)),
        Value::Array(values) => values.iter().all(|v| safe_input(v, clean)),
        Value::Number(n) => clean(&n.to_string()),
        Value::Null | Value::Bool(_) => true,
    }
}

/// Per-call only. Keep earlier leases until the last attempt has finished.
/// Reject the entire answer before any text, tool input or media is published.
#[derive(Default)]
pub(super) struct Secrets(RefCell<BTreeSet<String>>);

impl Secrets {
    fn add(&self, value: &str) {
        let value = value.trim();
        if !value.is_empty() {
            self.0.borrow_mut().insert(value.to_owned());
        }
    }

    fn of(def: &Definition) -> Self {
        let secrets = Self::default();
        secrets.headers(&def.extra_headers);
        if let Some(base) = &def.base_url {
            secrets.add(base.trim().trim_end_matches('/'));
        }
        if let Some(path) = &def.responses_path {
            secrets.add(path);
        }
        secrets
    }

    fn headers(&self, headers: &Headers) {
        for value in headers.values() {
            self.add(value);
            if let Some((scheme, token)) = value.trim().split_once(char::is_whitespace)
                && (scheme.eq_ignore_ascii_case("bearer") || scheme.eq_ignore_ascii_case("basic"))
            {
                self.add(token);
            }
        }
    }

    pub(super) fn record(&self, lease: &Resolved, account: Option<&str>) {
        for value in [
            lease.credential.as_deref(),
            lease.account.as_deref(),
            lease.copilot_oauth.as_deref(),
            lease.responses_path.as_deref(),
            lease.cloud_project.as_deref(),
            account,
        ]
        .into_iter()
        .flatten()
        {
            self.add(value);
        }
        if let Some(base) = &lease.token_base {
            self.add(base.trim().trim_end_matches('/'));
        }
        if let Some(headers) = &lease.headers {
            self.headers(headers);
        }
    }

    fn permits(&self, reply: &FinalResponse) -> bool {
        let secrets = self.0.borrow();
        let clean = |text: &str| !secrets.iter().any(|value| text.contains(value));
        let mut text = String::new();
        for part in &reply.parts {
            match &part.content {
                Content::Text { text: value } => text.push_str(value),
                Content::ToolCall(tool)
                    if clean(&tool.id) && clean(&tool.name) && safe_input(&tool.input, &clean) => {}
                Content::ToolCall(_)
                | Content::ToolResult { .. }
                | Content::Thinking { .. }
                | Content::Image { .. }
                | Content::Audio { .. }
                | Content::Video { .. }
                | Content::Document { .. } => return false,
            }
        }
        clean(&text)
            && reply.generated_images.iter().all(|img| {
                clean(&img.media_type)
                    && clean(&img.data)
                    && vis_codec::base64::base64_decode(&img.data)
                        .is_some_and(|bytes| clean(&String::from_utf8_lossy(&bytes)))
            })
    }
}

struct CheckedHttp(Rc<dyn HttpPort>);

/// Return to the host gate once, and ask for the next poll at once.
async fn pass_gate() {
    let mut first = true;
    poll_fn(|cx| {
        if std::mem::take(&mut first) {
            cx.waker().wake_by_ref();
            Poll::Pending
        } else {
            Poll::Ready(())
        }
    })
    .await;
}

impl HttpPort for CheckedHttp {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            // Return to the host gate before every send, including immediate retries.
            pass_gate().await;
            self.0.send(request).await
        })
    }
}

/// Drop what the call shares with its session, and every way to another route.
fn isolate(call: &mut CallRequest, model: &str) {
    call.extra_body = None;
    call.history = None;
    call.cache = None;
    call.turn_features = Some(
        [
            "provider_fallback",
            "refusal_fallback",
            "vision_fallback_describe",
        ]
        .map(|name| (name.into(), Value::Bool(false)))
        .into_iter()
        .collect(),
    );
    let session = vis_codec::etag::sha256_hex(call.run.session_id.as_bytes());
    let request = call.request_mut();
    request.evicted_image = None;
    request.cache_account = None;
    request.cache_key = Some(format!("vis-private-{session}"));
    model.clone_into(&mut request.model);
}

impl ModelDriver {
    pub fn allows_private_model(&self, provider: &str, model: &str) -> bool {
        self.0.project_health.is_none()
            && self.0.config.borrow().providers.iter().any(|def| {
                def.id == provider
                    && !def.project
                    && def.extra_body.is_empty()
                    && def.models.iter().filter(|m| m.name == model).count() == 1
                    && self.0.credentials.permits_private_provider(def)
            })
    }

    /// A snapshot of the exact machine fleet. Invalidate outstanding grants on
    /// configuration reload and account changes, even when the IDs stay the same.
    pub fn fleet_revision(&self) -> Rc<()> {
        self.0.revision.borrow().clone()
    }

    /// A driver with only `def` and fresh state. It shares the spend limit.
    fn private_driver(&self, def: Definition) -> Self {
        let mut builder = Self::builder(
            Configured {
                providers: vec![def],
                ..Default::default()
            },
            Rc::new(CheckedHttp(self.0.http.clone())),
            self.0.clock.clone(),
            self.0.timer.clone(),
            self.0.credentials.clone(),
        )
        .with_policy(Rc::new(()), self.0.timeouts)
        .with_retry_policy(self.0.retry.clone());
        builder.0.spend = self.0.spend.clone();
        builder.build()
    }

    /// The host must authorize the session and route on each poll. This future
    /// never runs detached and dropping it stops the underlying request.
    pub async fn private_request(
        &self,
        mut call: CallRequest,
        revision: &Rc<()>,
    ) -> Option<FinalResponse> {
        let route = call.route.clone()?;
        if !self.allows_private_model(&route.provider, &route.model)
            || !Rc::ptr_eq(revision, &self.fleet_revision())
        {
            return None;
        }
        let mut def = self
            .0
            .config
            .borrow()
            .providers
            .iter()
            .find(|def| !def.project && def.id == route.provider)?
            .clone();
        def.models.retain(|model| model.name == route.model);
        let model = def.models.first()?;
        if !model
            .vision
            .unwrap_or_else(|| model.input_modalities.contains("image"))
            && call
                .request
                .messages
                .iter()
                .flat_map(|m| &m.parts)
                .any(|p| matches!(p.content, Content::Image { .. }))
        {
            return None;
        }
        let secrets = Secrets::of(&def);
        let private = self.private_driver(def);
        isolate(&mut call, &route.model);
        let slot = Slot {
            private: Some(secrets),
            ..Slot::silent()
        };
        let mut response = Box::pin(private.run(&call, &slot));
        let mut reply = poll_fn(|cx| {
            if !Rc::ptr_eq(revision, &self.fleet_revision()) {
                return Poll::Ready(None);
            }
            response.as_mut().poll(cx).map(Result::ok)
        })
        .await?;
        if !Rc::ptr_eq(revision, &self.fleet_revision())
            || reply.route.as_ref() != Some(&route)
            || reply.continuation.model_fallback.is_some()
        {
            return None;
        }
        reply.continuation = Default::default();
        reply
            .parts
            .retain(|part| !matches!(part.content, Content::Thinking { .. }));
        if matches!(reply.finish, Some(FinishReason::Other(_))) {
            reply.finish = Some(FinishReason::Incomplete);
        }
        slot.private.as_ref()?.permits(&reply).then_some(reply)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_llm_providers::canonical::{GeneratedImage, ToolCall};

    #[test]
    fn private_reply_checks_all_leases_and_decoded_values() {
        let secrets = Secrets::default();
        for token in ["FIRST_CANARY", "SECOND_CANARY"] {
            secrets.record(
                &Resolved {
                    credential: Some(token.into()),
                    token_base: Some(" https://lease.invalid/ ".into()),
                    responses_path: Some("/custom-path".into()),
                    account: Some("PROVIDER_ACCOUNT".into()),
                    headers: Some([("x-service".into(), " Bearer HEADER_CANARY ".into())].into()),
                    ..Default::default()
                },
                Some("LOCAL_ACCOUNT"),
            );
        }
        let mut reply = FinalResponse::default();
        for value in [
            "FIRST_CANARY",
            "SECOND_CANARY",
            "https://lease.invalid",
            "/custom-path",
            "HEADER_CANARY",
            "LOCAL_ACCOUNT",
            "PROVIDER_ACCOUNT",
        ] {
            for input in [
                serde_json::json!({"nested":[{"value":value}]}),
                serde_json::json!({"nested":[{(value):true}]}),
            ] {
                reply.parts = vec![
                    Content::ToolCall(ToolCall {
                        id: "call".into(),
                        name: "py3".into(),
                        input,
                    })
                    .into(),
                ];
                assert!(!secrets.permits(&reply));
            }
        }
        reply.parts = ["FIRST_", "CANARY"]
            .map(|s| Content::Text { text: s.into() }.into())
            .into();
        assert!(!secrets.permits(&reply));
        reply.parts.clear();
        reply.generated_images.push(GeneratedImage {
            media_type: "image/png".into(),
            data: vis_codec::base64::base64_encode(b"\xffFIRST_CANARY"),
        });
        assert!(!secrets.permits(&reply));
    }
}
