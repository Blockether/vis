//! The last mask before a request leaves for a provider. Requests and tool output are
//! masked when they arrive; this pass also covers text that took another way, such as
//! a value stored after it reached the transcript, a session title or an MCP sampling
//! request. Markers stay as they are.

use std::future::{Future, poll_fn};
use std::num::NonZeroU64;
use std::pin::Pin;
use std::sync::{Arc, Weak};
use std::task::{Context, Poll};

use serde_json::Value;
use vis_engine::driver::{CallRequest, InputObserver, Provider, ProviderFrame, ProviderStream};
use vis_engine::provider_failure::Failure;
use vis_gateway_core::Gateway;
use vis_gateway_core::secrets::{Origin, SecretRow, Secrets, TransientMask};
use vis_gateway_core::turns::Sharing;
use vis_llm_providers::canonical::{
    CanonicalRequest, Check, Content, FailureCode, StreamEvent, StreamFailure,
};
use vis_llm_providers::ports::BoxFuture;

/// A provider whose requests are masked with the secrets of one session.
pub(crate) struct Guarded {
    inner: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    handover: Handover,
    sampling: bool,
}

/// `provider`, masked with the secrets of `sid`.
pub(crate) fn guarded(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
    epoch: u64,
) -> Arc<dyn Provider> {
    wrap(provider, gateway, sid, epoch, false, None)
}

/// The session's normal provider, gated by the Space message's live authority.
pub(super) fn shared(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
    epoch: u64,
    sharing: Sharing,
) -> Arc<Guarded> {
    wrap(provider, gateway, sid, epoch, false, Some(sharing))
}

/// The server supplies all text of a sampling request, including the system prompt.
pub(crate) fn sampling(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
    epoch: u64,
) -> Arc<dyn Provider> {
    wrap(provider, gateway, sid, epoch, true, None)
}

fn wrap(
    provider: Arc<dyn Provider>,
    gateway: Weak<Gateway>,
    sid: &str,
    epoch: u64,
    sampling: bool,
    sharing: Option<Sharing>,
) -> Arc<Guarded> {
    Arc::new(Guarded {
        sampling,
        inner: provider,
        gateway,
        handover: Handover {
            sid: sid.to_owned(),
            epoch,
            selected: sharing
                .as_ref()
                .and_then(|s| s.message.map(|_| Default::default())),
            sharing,
        },
    })
}

impl Provider for Guarded {
    fn request(&self, call: CallRequest) -> BoxFuture<'_, Result<Stream, StreamFailure>> {
        Box::pin(self.open_stream(call))
    }
}

impl Guarded {
    pub(super) fn selected(&self) -> Option<super::sharing::Selected> {
        self.handover.selected.clone()
    }

    async fn open_stream(&self, mut call: CallRequest) -> Result<Stream, StreamFailure> {
        let gw = self
            .gateway
            .upgrade()
            .ok_or_else(vis_injection_guard::unavailable)?;
        let sid = &self.handover.sid;
        let shared = self.handover.sharing.is_some();
        let mut revision = mask(&gw, sid, &mut call, shared).await?;
        call.inspect(gw.services().turns.as_ref(), sid, self.sampling)
            .await?;
        let mut wait = RegistryWait::default();
        let mut request = loop {
            // Inspection and registry contention can both outlive a secret update.
            if gw.secrets().lock().revision() != revision {
                revision = mask(&gw, sid, &mut call, shared).await?;
            }
            let mut pending = Some(call);
            if let Ok(result) = self
                .handover
                .attempt(|| pending.take().map(|call| self.inner.request(call)))
            {
                break result?.ok_or_else(sharing_revoked)?;
            }
            call = pending.ok_or_else(sharing_revoked)?;
            wait.delay()?.await;
        };
        let mut wait = RegistryWait::default();
        let inner =
            poll_fn(
                |cx| match wait.poll(&self.handover, cx, |cx| request.as_mut().poll(cx)) {
                    Ok(Poll::Ready(Err(failure))) if self.handover.selected.is_some() => {
                        Poll::Ready(Err(super::sharing::public_failure(failure)))
                    }
                    Ok(poll) => poll,
                    Err(failure) => Poll::Ready(Err(failure)),
                },
            )
            .await?;
        let stream: Stream = Box::pin(GuardedStream {
            inner: Some(inner),
            wait,
            observer: None,
            handover: self.handover.clone(),
        });
        Ok(stream)
    }
}

#[derive(Clone)]
struct Handover {
    sid: String,
    epoch: u64,
    sharing: Option<Sharing>,
    selected: Option<super::sharing::Selected>,
}

impl Handover {
    /// Pending work leaves the lock before the executor waits for its next wakeup.
    fn attempt<T>(
        &self,
        work: impl FnOnce() -> T,
    ) -> Result<Result<T, StreamFailure>, vis_gateway_core::turns::HandoffBusy> {
        let current_project = || {
            crate::host::project_work::accepts(&self.sid, self.epoch)
                .then(work)
                .ok_or_else(project_changed)
        };
        Ok(match &self.sharing {
            // Sharing already holds the project handover lock.
            Some(sharing) => sharing
                .try_hand_over(current_project)?
                .unwrap_or_else(|| Err(sharing_revoked())),
            None => crate::host::hand_over(current_project),
        })
    }
}

/// Only retry a check that never acquired the registry. Never retry transport work.
#[derive(Default)]
struct RegistryWait {
    delay_index: usize,
    sleep: Option<Pin<Box<tokio::time::Sleep>>>,
}

impl RegistryWait {
    fn delay(&mut self) -> Result<tokio::time::Sleep, StreamFailure> {
        let millis = [1, 2, 4, 8, 16, 32, 64, 128, 256, 512]
            .get(self.delay_index)
            .ok_or_else(|| StreamFailure {
                code: Some(FailureCode::SharingBusy.into()),
                message: "Could not confirm access to this shared session in time.".into(),
                status: None,
                reached_output: false,
            })?;
        self.delay_index = self.delay_index.saturating_add(1);
        Ok(tokio::time::sleep(std::time::Duration::from_millis(
            *millis,
        )))
    }

    fn poll<T>(
        &mut self,
        handover: &Handover,
        cx: &mut Context<'_>,
        work: impl FnOnce(&mut Context<'_>) -> Poll<T>,
    ) -> Result<Poll<T>, StreamFailure> {
        if let Some(sleep) = self.sleep.as_mut() {
            if sleep.as_mut().poll(cx).is_pending() {
                return Ok(Poll::Pending);
            }
            self.sleep = None;
        }
        if let Ok(result) = handover.attempt(|| work(cx)) {
            self.delay_index = 0;
            return result;
        }
        let mut delay = Box::pin(self.delay()?);
        if delay.as_mut().poll(cx).is_ready() {
            cx.waker().wake_by_ref();
        }
        self.sleep = Some(delay);
        Ok(Poll::Pending)
    }
}

fn sharing_revoked() -> StreamFailure {
    StreamFailure {
        code: Some(FailureCode::SharingRevoked.into()),
        message: "The session is no longer shared for this request.".into(),
        status: None,
        reached_output: false,
    }
}

fn project_changed() -> StreamFailure {
    StreamFailure {
        code: Some(FailureCode::ProjectChanged.into()),
        message: "The project changed while the model request was running.".into(),
        status: None,
        reached_output: false,
    }
}

/// The driver only starts its transport when the stream is polled.
struct GuardedStream {
    wait: RegistryWait,
    observer: Option<InputObserver>,
    inner: Option<Stream>,
    handover: Handover,
}

impl ProviderStream for GuardedStream {
    fn observe_input(self: Pin<&mut Self>, observer: InputObserver) {
        // Register under the same successful access check as the first frame.
        self.get_mut().observer = Some(observer);
    }

    fn poll_frame(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        let this = self.get_mut();
        let Some(inner) = &mut this.inner else {
            return Poll::Ready(None);
        };
        match this.wait.poll(&this.handover, cx, |cx| {
            if let Some(observer) = this.observer.take() {
                inner.as_mut().observe_input(observer);
            }
            inner.as_mut().poll_frame(cx)
        }) {
            Ok(Poll::Ready(None)) => {
                this.inner = None;
                Poll::Ready(None)
            }
            Ok(Poll::Ready(Some(frame))) => Poll::Ready(Some(match &this.handover.selected {
                Some(selected) => super::sharing::capture(selected, frame),
                None => frame,
            })),
            Ok(frame) => frame,
            Err(failure) => {
                // Drop pending transport work outside the handover lock.
                this.inner = None;
                Poll::Ready(Some(ProviderFrame::Failure(failure)))
            }
        }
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
            let stream: Stream = Box::pin(source);
            Ok(stream)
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
            let now = crate::server::wall_ms();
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

/// Mask `call` in place and return the revision of the secrets. Only an owner-context
/// call can store new secrets. Without the stored secrets nothing leaves.
async fn mask(
    gw: &Arc<Gateway>,
    sid: &str,
    call: &mut CallRequest,
    shared: bool,
) -> Result<u64, StreamFailure> {
    let now = i64::try_from(gw.ports().clock.wall_ms()).unwrap_or(i64::MAX);
    let work = |secrets: &mut Secrets| {
        let found = if shared {
            let mut transient = secrets.transient_mask(sid);
            let mut mask = Mask {
                source: MaskSource::Space(&mut transient),
                sid,
                now,
                is_first: true,
                found: Vec::new(),
            };
            guard_call(&mut mask, call);
            mask.is_first = false;
            guard_call(&mut mask, call);
            Vec::new()
        } else {
            mask_call(secrets, sid, call, now, gw.secrets_redact())
        };
        (found, secrets.revision())
    };
    let (found, revision) = gw.with_secrets(sid, work).await.map_err(|error| {
        glog!("Cannot read the secrets of a session: {error:?}");
        unreadable()
    })?;
    announce(gw, sid, found);
    Ok(revision)
}

fn unreadable() -> StreamFailure {
    StreamFailure {
        code: Some(FailureCode::SecretsUnavailable.into()),
        message: "Cannot read the stored secrets, so the request was not sent.".into(),
        status: None,
        reached_output: false,
    }
}

/// Look at the jail and mask under one lock, so that a reset of the secrets between
/// them cannot let a value out. Return the new secrets.
fn mask_call(
    secrets: &mut Secrets,
    sid: &str,
    call: &mut CallRequest,
    now: i64,
    redact: bool,
) -> Vec<SecretRow> {
    // Without the jail nothing is masked.
    if !secrets.masks(sid, redact) {
        return Vec::new();
    }
    let mut mask = Mask {
        source: MaskSource::Session(secrets),
        sid,
        now,
        is_first: true,
        found: Vec::new(),
    };
    guard_call(&mut mask, call);
    // An earlier text can hold a value that only a later one gave away. One pass is
    // enough, because it finds nothing new.
    if !mask.found.is_empty() {
        mask.is_first = false;
        guard_call(&mut mask, call);
    }
    mask.found
}

enum MaskSource<'a> {
    Session(&'a mut Secrets),
    Space(&'a mut TransientMask),
}

/// The secrets of one session, for one request.
struct Mask<'a> {
    source: MaskSource<'a>,
    sid: &'a str,
    now: i64,
    /// The first pass also looks for new secrets.
    is_first: bool,
    found: Vec<SecretRow>,
}

impl Mask<'_> {
    /// The masked text, when it is not the same.
    fn hide(&mut self, text: &str) -> Option<String> {
        let masked = match &mut self.source {
            MaskSource::Session(secrets) if self.is_first => {
                let masked = secrets.guard(self.sid, text, self.now);
                self.found.extend(masked.found);
                masked.text
            }
            MaskSource::Session(secrets) => secrets.cover_known(self.sid, text),
            MaskSource::Space(mask) if self.is_first => mask.guard(text),
            MaskSource::Space(mask) => mask.cover_known(text),
        };
        (masked != text).then_some(masked)
    }

    /// Names the secrets of the first pass. A message that it kept needs no other look
    /// until they change.
    fn rules(&self) -> Option<NonZeroU64> {
        match &self.source {
            MaskSource::Session(secrets) if self.is_first => secrets.stamp(self.sid),
            MaskSource::Session(_) | MaskSource::Space(_) => None,
        }
    }
}

/// Mask each text of `call`.
fn guard_call(mask: &mut Mask<'_>, call: &mut CallRequest) {
    if let Some(request) = guard_request(mask, &call.request) {
        call.replace_request(Arc::new(request));
    }
    let text = call.standing_context.as_deref();
    if let Some(text) = text.and_then(|text| mask.hide(text)) {
        call.standing_context = Some(text);
    }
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
fn guard_request(mask: &mut Mask<'_>, request: &CanonicalRequest) -> Option<CanonicalRequest> {
    let mut out: Option<CanonicalRequest> = None;
    for (m, message) in request.messages.iter().enumerate() {
        let rules = mask.rules();
        if rules.is_some_and(|rules| message.parts.has_passed(Check::Secrets, rules)) {
            continue;
        }
        let mut is_same = true;
        for (p, part) in message.parts.iter().enumerate() {
            let Some(content) = guard_content(mask, &part.content) else {
                continue;
            };
            is_same = false;
            let copy = out.get_or_insert_with(|| request.clone());
            // Only a changed message pays for its own copy of the parts.
            if let Some(part) = copy.messages.get_mut(m).and_then(|m| m.parts.get_mut(p)) {
                part.content = content;
            }
        }
        // A text can hold a new secret and still stay the same.
        if let Some(rules) = rules.filter(|rules| is_same && mask.rules() == Some(*rules)) {
            message.parts.pass(Check::Secrets, rules);
        }
    }
    out
}

fn guard_content(mask: &mut Mask<'_>, content: &Content) -> Option<Content> {
    match content {
        Content::Text { text } => mask.hide(text).map(|text| Content::Text { text }),
        Content::ToolResult { id, text, is_error } => {
            mask.hide(text).map(|text| Content::ToolResult {
                id: id.clone(),
                text,
                is_error: *is_error,
            })
        }
        Content::ToolCall(call) => {
            let mut input = call.input.clone();
            guard_value(mask, &mut input).then(|| {
                let mut call = call.clone();
                call.input = input;
                Content::ToolCall(call)
            })
        }
        Content::Document {
            name,
            media_type,
            data,
        } if matches!(mask.source, MaskSource::Space(_)) => {
            mask.hide(name).map(|name| Content::Document {
                name,
                media_type: media_type.clone(),
                data: data.clone(),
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
fn guard_value(mask: &mut Mask<'_>, value: &mut Value) -> bool {
    match value {
        Value::String(text) => mask.hide(text).map(|masked| *text = masked).is_some(),
        Value::Array(items) => items
            .iter_mut()
            .fold(false, |any, item| guard_value(mask, item) | any),
        Value::Object(fields) => fields
            .values_mut()
            .fold(false, |any, item| guard_value(mask, item) | any),
        Value::Null | Value::Bool(_) | Value::Number(_) => false,
    }
}

#[cfg(test)]
pub(crate) mod tests {
    fn call_with(request: CanonicalRequest) -> super::CallRequest {
        use super::{Arc, CallRequest};
        CallRequest {
            run: vis_engine::driver::Run {
                session_id: "sid".into(),
                turn_id: "tid".into(),
                run_id: "rid".into(),
            },
            request: Arc::new(request),
            reasoning_default: None,
            standing_context: None,
            route: None,
            iteration: 0,
            attempt: 0,
            extra_body: None,
            turn_features: None,
            cache: None,
            history: None,
        }
    }

    /// The default services have no store.
    fn without_a_store() -> std::sync::Arc<vis_gateway_core::Gateway> {
        use std::sync::Arc;
        use vis_gateway_core::testing::{CountedIds, InlineSpawner, ManualClock};
        Arc::new(vis_gateway_core::Gateway::with_services(
            vis_gateway_core::Config::default(),
            vis_gateway_core::Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            vis_gateway_core::ports::Readiness::Ready,
            vis_gateway_core::services::Services::default(),
        ))
    }

    #[test]
    fn output_stays_out_of_the_history_when_the_secrets_cannot_be_read() {
        let text = super::super::fallback_mask(&without_a_store(), "sid", "a plain password");
        assert!(!text.contains("password"), "{text}");
    }

    /// A request leaves only when the stored secrets can be read.
    #[tokio::test]
    async fn no_request_leaves_when_the_secrets_cannot_be_read() {
        use super::*;
        struct Closed;
        impl Provider for Closed {
            fn request(
                &self,
                _: CallRequest,
            ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
                panic!("the request left");
            }
        }
        let gateway = without_a_store();
        let call = call_with(CanonicalRequest::default());
        let (_, sharing) = grant();
        for provider in [
            guarded(Arc::new(Closed), Arc::downgrade(&gateway), "sid", 0),
            shared(
                Arc::new(Closed),
                Arc::downgrade(&gateway),
                "sid",
                0,
                sharing,
            ),
        ] {
            let refusal = provider.request(call.clone()).await.err().unwrap();
            assert_eq!(refusal.known(), Some(FailureCode::SecretsUnavailable));
        }
    }

    use super::*;
    use std::sync::OnceLock;
    use vis_codec::lock::Lock;
    use vis_gateway_core::{
        services::{ApiFuture, Services},
        store::{SessionFacts, Store, StoreFuture},
        testing::{CountedIds, InlineSpawner, ManualClock},
        turns::{Inspection, Turns},
    };

    /// A jailed session without stored secrets.
    struct Jailed;
    impl Store for Jailed {
        fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
            Box::pin(async { Ok(None) })
        }
        fn secret_jail(&self, _: String) -> StoreFuture<'_, bool> {
            Box::pin(async { Ok(true) })
        }
        fn secret_rows(&self, _: String) -> StoreFuture<'_, Vec<SecretRow>> {
            Box::pin(async { Ok(Vec::new()) })
        }
    }

    const FOUND: &str = "DB_PASSWORD=Tr0ub4dor&3x";

    /// Another task finds a secret while the inspection waits.
    #[derive(Default)]
    struct Finds(OnceLock<Weak<Gateway>>);
    impl Turns for Finds {
        fn inspect_tool<'a>(&'a self, sid: &'a str, _: &'a str) -> ApiFuture<'a, Inspection> {
            if let Some(gateway) = self.0.get().and_then(Weak::upgrade) {
                let masked = gateway.secrets().lock().mask(sid, FOUND, 1);
                assert_eq!(masked.found.len(), 1);
            }
            Box::pin(async { Ok(Inspection::Pass) })
        }
    }

    /// Keeps the messages that leave.
    #[derive(Default)]
    struct Sent(Lock<String>);
    impl Provider for Sent {
        fn request(
            &self,
            call: CallRequest,
        ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
            self.0.set(format!("{:?}", call.request.messages));
            Box::pin(async { Err(unreadable()) })
        }
    }

    /// What the provider gets for these tool results.
    async fn sent(results: &[&str], is_found_elsewhere: bool) -> String {
        dispatch(results, is_found_elsewhere, false, None).await
    }

    struct Deferred(bool);

    impl Provider for Deferred {
        fn request(&self, _: CallRequest) -> BoxFuture<'_, Result<Stream, StreamFailure>> {
            Box::pin(async move {
                if self.0 {
                    tokio::task::yield_now().await;
                }
                Ok(Box::pin(Deferred(false)) as Stream)
            })
        }
    }

    impl ProviderStream for Deferred {
        fn poll_frame(
            mut self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<ProviderFrame>> {
            if !self.0 {
                self.0 = true;
                return Poll::Pending;
            }
            Poll::Ready(Some(ProviderFrame::Reply(Box::default())))
        }
    }

    fn close(sid: &str) {
        drop(crate::host::project_work::Fence::close(vec![sid.to_owned()]).unwrap());
    }

    struct Grant(Lock<bool>);

    impl vis_gateway_core::turns::Handoff for Grant {
        fn guarded(&self, work: &mut dyn FnMut()) {
            crate::host::hand_over(|| {
                let live = self.0.lock();
                if *live {
                    work();
                }
            });
        }

        fn publish(
            &self,
            _: String,
            _: Vec<vis_gateway_core::turns::CopyFile>,
        ) -> vis_codec::future::BoxFuture<'_, ()> {
            panic!("a provider guard must not publish");
        }
    }

    fn grant() -> (Arc<Grant>, Sharing) {
        let grant = Arc::new(Grant(Lock::new(true)));
        let sharing = Sharing::new("space".into(), 1, grant.clone());
        (grant, sharing)
    }

    #[tokio::test]
    async fn shared_send_timeout_is_not_revocation_or_provider_auth() {
        let mut wait = RegistryWait::default();
        let mut delays = 0;
        let error = loop {
            match wait.delay() {
                Ok(_) => delays += 1,
                Err(error) => break error,
            }
            assert!(delays <= 10);
        };
        assert!(delays > 0);
        assert_eq!(error.known(), Some(FailureCode::SharingBusy));
        let failure = Failure::from_stream(error, 0);
        let vis_contract::content::Block::Error(card) = failure.card("test", None, FAILED) else {
            panic!("expected access timeout")
        };
        assert_eq!(card.code, "sharing_busy");
        assert_eq!(card.retryable, Some(false));
        assert!(card.message.contains("in time"));
    }

    #[test]
    fn shared_send_refusal_is_not_a_provider_login_failure() {
        let failure = Failure::from_stream(sharing_revoked(), 0);
        assert_ne!(
            failure.details().category,
            vis_contract::failure::Category::Auth
        );
        let vis_contract::content::Block::Error(card) =
            failure.card("test", None, &failure.stream.message)
        else {
            panic!("expected error card")
        };
        assert_eq!(card.code, "sharing_revoked");
        assert_eq!(card.retryable, Some(false));
        assert!(card.next_step.unwrap().contains("Space"));
        let vis_contract::content::Block::Error(masked) = failure.card("test", None, FAILED) else {
            panic!("expected member card")
        };
        assert!(!masked.message.contains(FAILED));
        let auth = StreamFailure {
            code: Some(FailureCode::Auth.into()),
            message: "API key revoked".into(),
            status: Some(401),
            reached_output: false,
        };
        assert_eq!(
            Failure::from_stream(auth, 0).details().category,
            vis_contract::failure::Category::Auth
        );
    }

    #[cfg(all(unix, feature = "identity-bootstrap"))]
    pub(crate) async fn shared_send_stream(sharing: Sharing) -> Stream {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        let provider = shared(
            Arc::new(Deferred(false)),
            Arc::downgrade(&gateway),
            "shared-busy",
            0,
            sharing,
        );
        let mut stream = provider
            .request(call_with(CanonicalRequest::default()))
            .await
            .unwrap();
        let mut cx = Context::from_waker(std::task::Waker::noop());
        assert!(stream.as_mut().poll_frame(&mut cx).is_pending());
        stream
    }

    #[tokio::test]
    async fn restored_sharing_cannot_create_a_provider_request() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        let sharing = serde_json::from_str(r#"{"space":"space","message":1}"#).unwrap();
        let sent = Arc::new(Sent::default());
        let provider = shared(
            sent.clone(),
            Arc::downgrade(&gateway),
            "restored",
            0,
            sharing,
        );
        let failure = provider
            .request(call_with(CanonicalRequest::default()))
            .await
            .err();
        assert_eq!(failure, Some(sharing_revoked()));
        assert!(sent.0.lock().is_empty());
    }

    #[tokio::test]
    async fn revoking_sharing_rejects_a_pending_provider_future() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        let (grant, sharing) = grant();
        let provider = shared(
            Arc::new(Deferred(true)),
            Arc::downgrade(&gateway),
            "shared-future",
            0,
            sharing,
        );
        let mut future = provider.request(call_with(CanonicalRequest::default()));
        let mut cx = Context::from_waker(std::task::Waker::noop());
        assert!(future.as_mut().poll(&mut cx).is_pending());
        grant.0.set(false);
        let Poll::Ready(Err(failure)) = future.as_mut().poll(&mut cx) else {
            panic!("a revoked shared provider future was polled again");
        };
        assert_eq!(failure, sharing_revoked());
    }

    #[tokio::test]
    async fn revoking_sharing_rejects_initial_and_pending_provider_streams() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        for poll_before_revocation in [false, true] {
            let (grant, sharing) = grant();
            let provider = shared(
                Arc::new(Deferred(false)),
                Arc::downgrade(&gateway),
                "shared-stream",
                0,
                sharing,
            );
            let mut stream = provider
                .request(call_with(CanonicalRequest::default()))
                .await
                .unwrap();
            let mut cx = Context::from_waker(std::task::Waker::noop());
            if poll_before_revocation {
                assert!(stream.as_mut().poll_frame(&mut cx).is_pending());
            }
            grant.0.set(false);
            assert_eq!(
                stream.as_mut().poll_frame(&mut cx),
                Poll::Ready(Some(ProviderFrame::Failure(sharing_revoked())))
            );
            assert_eq!(stream.as_mut().poll_frame(&mut cx), Poll::Ready(None));
        }
    }

    #[tokio::test]
    async fn a_live_grant_does_not_bypass_a_project_change() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        let (_, sharing) = grant();
        let sid = "shared-project-change";
        let sent = Arc::new(Sent::default());
        let provider = shared(sent.clone(), Arc::downgrade(&gateway), sid, 0, sharing);
        close(sid);
        let failure = provider
            .request(call_with(CanonicalRequest::default()))
            .await
            .err();
        assert_eq!(failure, Some(project_changed()));
        assert!(sent.0.lock().is_empty());
    }

    #[tokio::test]
    async fn a_project_change_rejects_a_pending_provider_future() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        let sid = "pending-provider-future";
        let provider = guarded(Arc::new(Deferred(true)), Arc::downgrade(&gateway), sid, 0);
        let mut future = provider.request(call_with(CanonicalRequest::default()));
        let mut cx = Context::from_waker(std::task::Waker::noop());
        assert!(future.as_mut().poll(&mut cx).is_pending());
        close(sid);
        let Poll::Ready(Err(failure)) = future.as_mut().poll(&mut cx) else {
            panic!("a revoked provider future was polled again");
        };
        assert_eq!(failure, project_changed());
    }

    #[tokio::test]
    async fn a_project_change_rejects_initial_and_pending_provider_streams() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        for (sid, poll_before_change) in
            [("before-stream-poll", false), ("after-stream-poll", true)]
        {
            let provider = guarded(Arc::new(Deferred(false)), Arc::downgrade(&gateway), sid, 0);
            let mut stream = provider
                .request(call_with(CanonicalRequest::default()))
                .await
                .unwrap();
            let mut cx = Context::from_waker(std::task::Waker::noop());
            if poll_before_change {
                assert!(stream.as_mut().poll_frame(&mut cx).is_pending());
            }
            close(sid);
            assert_eq!(
                stream.as_mut().poll_frame(&mut cx),
                Poll::Ready(Some(ProviderFrame::Failure(project_changed())))
            );
            assert_eq!(stream.as_mut().poll_frame(&mut cx), Poll::Ready(None));
        }
    }

    #[tokio::test]
    async fn a_project_change_rejects_the_old_provider() {
        assert!(dispatch(&["private"], false, true, None).await.is_empty());
        assert!(
            dispatch(&["private"], false, false, None)
                .await
                .contains("private")
        );
    }

    fn gateway_with_jail(turns: Arc<Finds>) -> Arc<Gateway> {
        Arc::new(Gateway::with_services(
            vis_gateway_core::Config::default(),
            vis_gateway_core::Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            vis_gateway_core::ports::Readiness::Ready,
            Services {
                store: Arc::new(Jailed),
                turns,
                ..Services::default()
            },
        ))
    }

    async fn dispatch(
        results: &[&str],
        is_found_elsewhere: bool,
        stale: bool,
        sharing: Option<Sharing>,
    ) -> String {
        let turns = Arc::new(Finds::default());
        let gateway = gateway_with_jail(turns.clone());
        if is_found_elsewhere {
            turns.0.set(Arc::downgrade(&gateway)).unwrap();
        }
        let message = |text: &&str| {
            let result = Content::ToolResult {
                id: "c".into(),
                text: (*text).into(),
                is_error: false,
            };
            Message::new(Role::User, vec![result.into()])
        };
        let request = CanonicalRequest {
            messages: results.iter().map(message).collect(),
            ..CanonicalRequest::default()
        };
        let sent = Arc::new(Sent::default());
        let sid = if stale { "stale-provider" } else { "sid" };
        let epoch = crate::host::project_work::generation(sid);
        let weak = Arc::downgrade(&gateway);
        let provider: Arc<dyn Provider> = match sharing {
            Some(sharing) => shared(sent.clone(), weak, sid, epoch, sharing),
            None => guarded(sent.clone(), weak, sid, epoch),
        };
        if stale {
            drop(crate::host::project_work::Fence::close(vec![sid.to_owned()]).unwrap());
        }
        drop(provider.request(call_with(request)).await);
        sent.0.lock().clone()
    }

    #[tokio::test]
    async fn a_secret_that_is_found_late_does_not_leave() {
        let bare = "it is Tr0ub4dor&3x";
        let one = format!("{bare}\n{FOUND}");
        for (results, is_found_elsewhere) in [
            (&[bare][..], true),
            (&[bare, FOUND][..], false),
            (&[one.as_str()][..], false),
        ] {
            let text = sent(results, is_found_elsewhere).await;
            assert!(text.contains("it is [secret:"), "{text}");
            assert!(!text.contains("Tr0ub4dor"), "{text}");
        }
    }

    #[tokio::test]
    async fn shared_provider_checks_do_not_change_the_owner_vault() {
        let gateway = gateway_with_jail(Arc::new(Finds::default()));
        let sid = "shared-only-masking";
        gateway.secrets_load(sid).await.unwrap();
        let revision = gateway.secrets().lock().revision();
        for current in [false, true] {
            let (grant, sharing) = grant();
            grant.0.set(current);
            gateway.set_secrets_redact(!current);
            let sent = Arc::new(Sent::default());
            let provider = shared(sent.clone(), Arc::downgrade(&gateway), sid, 0, sharing);
            let message = |text: &str| {
                Message::new(Role::User, vec![Content::Text { text: text.into() }.into()])
            };
            let request = CanonicalRequest {
                messages: vec![message("it is Tr0ub4dor&3x"), message(FOUND)],
                ..CanonicalRequest::default()
            };
            drop(provider.request(call_with(request)).await);
            let text = sent.0.lock().clone();
            assert_eq!(text.is_empty(), !current);
            if current {
                assert!(text.contains("it is [secret hidden]"), "{text}");
                assert!(text.contains("DB_PASSWORD=[secret hidden]"), "{text}");
            }
            assert!(!text.contains("Tr0ub4dor"), "{text}");
            assert_eq!(gateway.secrets().lock().revision(), revision);
            assert!(gateway.secrets().lock().list(sid).is_empty());
        }
    }

    #[tokio::test]
    async fn a_shared_request_is_inspected_and_masked_again() {
        let (_, sharing) = grant();
        let text = dispatch(&["it is Tr0ub4dor&3x"], true, false, Some(sharing)).await;
        assert!(text.contains("it is [secret:"), "{text}");
        assert!(!text.contains("Tr0ub4dor"), "{text}");
    }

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
        let mut secrets = with_password();
        let out = guard_request(&mut first(&mut secrets), &request).expect("a change");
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
        assert!(guard_request(&mut first(&mut Secrets::default()), &request).is_none());
    }

    fn row(name: &str, value: &str) -> SecretRow {
        SecretRow {
            session: Some("sid".into()),
            name: name.into(),
            kind: "password".into(),
            source: vis_gateway_core::secrets::Source::Detected,
            value: value.into(),
            hosts: None,
            created_at: 1,
        }
    }

    fn with_password() -> Secrets {
        let mut secrets = Secrets::default();
        secrets.load("sid", vec![row("PW", "hunter2-long")]);
        secrets
    }

    fn first(secrets: &mut Secrets) -> Mask<'_> {
        Mask {
            source: MaskSource::Session(secrets),
            sid: "sid",
            now: 1,
            is_first: true,
            found: Vec::new(),
        }
    }

    /// Each step sends the whole history again.
    #[test]
    fn a_message_is_read_again_only_after_the_secrets_or_the_message_change() {
        let text =
            |text: &str| Message::new(Role::User, vec![Content::Text { text: text.into() }.into()]);
        let mut request = CanonicalRequest {
            messages: vec![text("the word is swordfish-9"), text("clean")],
            ..CanonicalRequest::default()
        };
        let mut secrets = with_password();
        let is_read = |secrets: &Secrets, request: &CanonicalRequest| {
            let rules = secrets.stamp("sid").unwrap();
            let is_new = |m: &Message| !m.parts.has_passed(Check::Secrets, rules);
            request.messages.iter().map(is_new).collect::<Vec<_>>()
        };
        assert_eq!(is_read(&secrets, &request), [true, true]);
        assert!(guard_request(&mut first(&mut secrets), &request).is_none());
        assert_eq!(is_read(&secrets, &request.clone()), [false, false]);
        // Another session has other secrets.
        let mut other = with_password();
        assert_eq!(is_read(&other, &request), [true, true]);
        assert!(guard_request(&mut first(&mut other), &request).is_none());
        // A write to a message, and a secret that arrives later.
        request.messages[1].parts[0].content = Content::Text {
            text: "pw hunter2-long".into(),
        };
        assert_eq!(is_read(&other, &request), [false, true]);
        let out = guard_request(&mut first(&mut other), &request).unwrap();
        assert!(!format!("{:?}", out.messages).contains("hunter2-long"));
        assert_eq!(is_read(&other, &request), [false, true]);
        other.put(row("WORD", "swordfish-9")).unwrap();
        let out = guard_request(&mut first(&mut other), &request).unwrap();
        assert!(format!("{:?}", out.messages).contains("the word is [secret:WORD]"));
    }
}
