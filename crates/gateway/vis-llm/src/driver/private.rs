//! A single private call uses one gateway route and fresh transient state.
//! No shared image descriptions, thread cursors, warm tasks or traffic journal.
use super::*;

use vis_llm_providers::ports::{HttpResponse, PortError};

struct CheckedHttp(Rc<dyn HttpPort>);

impl HttpPort for CheckedHttp {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            // Return to the host gate before every send, including immediate retries.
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
            self.0.send(request).await
        })
    }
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
        let private = builder.build();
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
        request.model.clone_from(&route.model);
        let slot = Slot::silent();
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
        Some(reply)
    }
}
