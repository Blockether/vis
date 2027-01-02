//! Exclusive live voice leases. The inference worker never owns an HTTP socket.

mod dictation;
mod media;
mod socket;
pub(crate) use media::speech_text;

use hyper::{Request, body::Incoming, upgrade::OnUpgrade};
use hyper_util::rt::TokioIo;
use ring::{
    digest::{SHA256, digest},
    hmac,
};
use std::{
    collections::BTreeMap,
    sync::{
        Arc, OnceLock,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use tokio::{sync::watch, task::JoinSet, time::Instant};
use vis_codec::{id::is_uuid, lock::Lock};
use vis_contract::{
    base64::base64_encode,
    transcription::Language,
    voice::{
        VoiceLimits, VoiceLiveCapabilities, VoiceLiveStart, VoiceReceipt, VoiceSnapshot,
        VoiceState, VoiceStateCapture, VoiceStateOutput, VoiceStateUtterance,
    },
};
use vis_gateway_core::{
    ApiError, Gateway, Header,
    ports::{LiveReadiness, Random, SpeechLanguage, SpeechSession},
    services::{ApiFuture, LiveKind, LiveStart, LiveTalk, VoiceMedia, VoiceTicket},
    voice_session::{TicketAdmission, close_state, initial_state},
};

use super::NativeRandom;
use crate::store::NativeStore;

const LEASE: Duration = Duration::from_secs(15);
const RETENTION: Duration = Duration::from_secs(300);
const MAX_SESSIONS: usize = 16;
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
const LOGIN_ENDED: &str = "login_ended";
const PATH_PREFIX: &str = "/v1/sessions/";
const PATH_MARKER: &str = "/voice/live/";

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
use super::identity::Login;

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
#[derive(Clone)]
pub(super) enum Access {
    Legacy,
    Owner(Login),
    Ticket,
    Denied,
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
tokio::task_local! {
    static ACCESS: Access;
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(super) async fn with_access<T>(access: Access, run: impl Future<Output = T>) -> T {
    ACCESS.scope(access, run).await
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
fn access() -> Access {
    ACCESS.try_with(Clone::clone).unwrap_or(Access::Legacy)
}

/// The recognizer knows only the primary subtag. No tag and `auto` leave the choice to it.
fn asr_language(tag: &str) -> SpeechLanguage {
    match tag.split('-').next().unwrap_or_default() {
        "" | "auto" => SpeechLanguage::Learned,
        primary if Language::from_wire(primary).is_some() => {
            SpeechLanguage::Named(primary.to_owned())
        }
        _ => SpeechLanguage::Detected,
    }
}

/// A provider engine that the start names. A local engine id stays `None`.
fn provider_engine(id: Option<String>) -> Option<String> {
    id.filter(|id| vis_gateway_core::ports::remote_engine(id))
}

struct Lease {
    dictation: bool,
    dictation_title: Option<String>,
    sid: String,
    id: String,
    // Use HMAC as the constant-time ticket verifier; never store the raw ticket.
    ticket_key: hmac::Key,
    ticket_tag: hmac::Tag,
    ticket_until: Instant,
    admission: TicketAdmission,
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    login: Option<Login>,
    active: AtomicBool,
    deadline: Lock<Instant>,
    closed: watch::Sender<Option<(&'static str, Instant)>>,
    state: Lock<VoiceState>,
    receipts: Lock<BTreeMap<u32, VoiceReceipt>>,
    capabilities: VoiceLiveCapabilities,
    limits: VoiceLimits,
    language: SpeechLanguage,
    /// Provider engines the client chose; `None` uses the local one.
    asr_engine: Option<String>,
    tts_engine: Option<String>,
    /// Without a speech engine the output stays muted and the answers stay text.
    speaks: bool,
}

impl Lease {
    fn live(&self) -> bool {
        self.closed.borrow().is_none() && Instant::now() < self.deadline.get()
    }

    fn touch(&self) {
        self.deadline.set(Instant::now() + LEASE);
    }

    /// The recognizer learns the spoken language per session.
    fn speech_session(&self) -> SpeechSession {
        SpeechSession {
            id: self.sid.clone(),
            title: self.dictation_title.clone(),
        }
    }

    fn state(&self) -> VoiceState {
        self.state.lock().clone()
    }

    fn close(&self, reason: &'static str) {
        if self.closed.send_if_modified(|closed| {
            if closed.is_some() {
                return false;
            }
            *closed = Some((reason, Instant::now()));
            true
        }) {
            close_state(&mut self.state.lock());
        }
    }

    fn started(&self, client_id: String, ticket: String) -> VoiceLiveStart {
        let (sid, id) = (&self.sid, &self.id);
        VoiceLiveStart {
            voice_session_id: id.as_str().into(),
            client_id,
            media_path: format!("{PATH_PREFIX}{sid}{PATH_MARKER}{id}/media"),
            ticket,
            state: self.state(),
            limits: self.limits,
            capabilities: self.capabilities.clone(),
        }
    }

    fn snapshot(&self) -> VoiceSnapshot {
        VoiceSnapshot {
            state: self.state(),
            receipts: self.receipts.lock().values().cloned().collect(),
        }
    }
}

#[derive(Default)]
pub(crate) struct Registry {
    sessions: Lock<BTreeMap<String, Arc<Lease>>>,
    media: Lock<JoinSet<()>>,
    port: Lock<Option<Arc<vis_inference::NativeInference>>>,
    store: OnceLock<Arc<NativeStore>>,
    /// Dev builds only: where each live voice session keeps its audio, cuts and timings.
    record: OnceLock<std::path::PathBuf>,
}

impl Registry {
    pub(super) fn record_to(&self, dir: std::path::PathBuf) {
        assert!(
            self.record.set(dir).is_ok(),
            "set the voice record directory once"
        );
    }

    pub(super) fn bind_store(&self, store: Arc<NativeStore>) {
        assert!(self.store.set(store).is_ok(), "bind the voice store once");
    }

    pub(super) fn bind(&self, port: Arc<vis_inference::NativeInference>) {
        self.port.replace(Some(port));
    }

    fn prune(&self) {
        while self.media.lock().try_join_next().is_some() {}
        let now = Instant::now();
        self.sessions.lock().retain(|_, lease| {
            if !lease.live() {
                lease.close("lease_expired");
            }
            if lease.dictation {
                return lease.active.load(Ordering::SeqCst) || lease.live();
            }
            lease.active.load(Ordering::SeqCst)
                || lease
                    .closed
                    .borrow()
                    .is_none_or(|(_, at)| now.saturating_duration_since(at) < RETENTION)
        });
    }

    fn get(&self, sid: &str, id: &str) -> Option<Arc<Lease>> {
        self.prune();
        self.sessions
            .lock()
            .get(id)
            .filter(|row| row.sid == sid)
            .cloned()
    }

    // Called with the registry locked so parallel starts cannot take the same slot.
    fn check_capacity(
        rows: &BTreeMap<String, Arc<Lease>>,
        dictation: bool,
    ) -> Result<(), ApiError> {
        if rows.values().any(|row| {
            (!dictation || !row.dictation) && (row.live() || row.active.load(Ordering::SeqCst))
        }) {
            return Err(refusal(409, "voice_busy"));
        }
        if rows.len() >= MAX_SESSIONS
            || (dictation && rows.values().filter(|row| row.dictation).count() >= 4)
        {
            return Err(refusal(429, "voice_session_limit"));
        }
        Ok(())
    }

    pub(super) async fn stop(&self) {
        for lease in self.sessions.lock().values() {
            lease.close("gateway_stopped");
        }
        let mut tasks = self.media.take();
        let _ = tokio::time::timeout(Duration::from_secs(2), async {
            while tasks.join_next().await.is_some() {}
        })
        .await;
        tasks.shutdown().await;
    }

    pub(super) fn attach(&self, request: Upgrade, gateway: Arc<Gateway>) {
        let Some(lease) = self.get(&request.sid, &request.id) else {
            return;
        };
        let Some(port) = self.port.lock().clone() else {
            return;
        };
        let Some(store) = self.store.get().cloned() else {
            return;
        };
        if !lease.admission.is_claimed() || lease.active.swap(true, Ordering::SeqCst) {
            return;
        }
        let record = self.record.get().cloned();
        self.media.lock().spawn(async move {
            let guard = Attachment(lease.clone());
            if let Ok(Ok(socket)) = tokio::time::timeout(LEASE, request.transport).await {
                let run = async {
                    if lease.dictation {
                        dictation::run(TokioIo::new(socket), lease.clone(), port).await;
                    } else {
                        media::run(
                            TokioIo::new(socket),
                            lease.clone(),
                            port,
                            gateway,
                            store,
                            record,
                        )
                        .await;
                    }
                };
                #[cfg(all(
                    feature = "identity-bootstrap",
                    any(target_os = "macos", target_os = "linux")
                ))]
                if let Some(login) = &lease.login {
                    // Drop the transport immediately. Polling a cancelled worker even
                    // once more can complete a pending transcript or audio write.
                    tokio::select! {
                        biased;
                        () = login.owner_media_ended() => lease.close(LOGIN_ENDED),
                        () = run => {}
                    }
                    return;
                }
                run.await;
            }
            drop(guard);
        });
    }
}

struct Attachment(Arc<Lease>);

impl Drop for Attachment {
    fn drop(&mut self) {
        self.0.close("connection_closed");
        self.0.active.store(false, Ordering::SeqCst);
    }
}

fn refusal(status: u16, code: &'static str) -> ApiError {
    ApiError::new(status, code, "Live voice is not available for this request")
}

struct IssuedTicket {
    value: String,
    key: hmac::Key,
    tag: hmac::Tag,
}

impl IssuedTicket {
    fn issue() -> Result<Self, ApiError> {
        let mut raw = [0; 32];
        let mut secret = [0; 32];
        if !NativeRandom.fill(&mut raw) || !NativeRandom.fill(&mut secret) {
            return Err(start_failed());
        }
        let value = base64_encode(&raw)
            .trim_end_matches('=')
            .replace('+', "-")
            .replace('/', "_");
        let key = hmac::Key::new(hmac::HMAC_SHA256, &secret);
        let tag = hmac::sign(&key, digest(&SHA256, value.as_bytes()).as_ref());
        Ok(Self { value, key, tag })
    }
}

fn start_failed() -> ApiError {
    refusal(500, "voice_start_failed")
}

impl VoiceMedia for Registry {
    fn start(&self, request: LiveStart) -> ApiFuture<'_, VoiceLiveStart> {
        Box::pin(async move {
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            let login = match access() {
                Access::Legacy => None,
                Access::Owner(login) => Some(login),
                Access::Ticket | Access::Denied => return Err(refusal(401, "unauthorized")),
            };
            self.prune();
            let mut rows = self.sessions.lock();
            let (dictation, dictation_title, talk) = match request.kind {
                LiveKind::Dictation { title } => (true, title, LiveTalk::default()),
                LiveKind::Talk(talk) => (false, None, talk),
            };
            Self::check_capacity(&rows, dictation)?;
            let id = NativeRandom.uuid().ok_or_else(start_failed)?;
            let IssuedTicket { value, key, tag } = IssuedTicket::issue()?;
            let until = Instant::now() + LEASE;
            let speaks = request.readiness.speaks(talk.tts_engine.as_deref());
            let mut capabilities = request.readiness.capabilities();
            capabilities.engines.tts.available = speaks;
            let mut state = initial_state(&id, talk.is_muted);
            if !speaks {
                state.output = VoiceStateOutput::Muted;
            }
            let lease = Lease {
                dictation,
                dictation_title,
                sid: request.session,
                id: id.clone(),
                ticket_key: key,
                ticket_tag: tag,
                ticket_until: until,
                admission: TicketAdmission::new(request.origin),
                #[cfg(all(
                    feature = "identity-bootstrap",
                    any(target_os = "macos", target_os = "linux")
                ))]
                login,
                active: AtomicBool::new(false),
                deadline: Lock::new(until),
                closed: watch::channel(None).0,
                state: Lock::new(state),
                receipts: Lock::default(),
                capabilities,
                limits: LiveReadiness::limits(),
                asr_engine: provider_engine(talk.asr_engine),
                tts_engine: provider_engine(talk.tts_engine),
                speaks,
                language: asr_language(&talk.language),
            };
            let created = lease.started(talk.client_id, value);
            rows.insert(id, Arc::new(lease));
            Ok(created)
        })
    }

    fn snapshot(&self, session: String, voice: String) -> ApiFuture<'_, Option<VoiceSnapshot>> {
        Box::pin(async move {
            if let Some(row) = self.get(&session, &voice) {
                return Ok(Some(row.snapshot()));
            }
            let Some(store) = self.store.get().filter(|_| is_uuid(&voice)) else {
                return Ok(None);
            };
            let receipts = store.voice_admissions(session, voice.clone()).await?;
            Ok((!receipts.is_empty()).then(|| VoiceSnapshot {
                state: VoiceState {
                    capture: VoiceStateCapture::Off,
                    utterance: VoiceStateUtterance::Admitted,
                    ..initial_state(&voice, true)
                },
                receipts,
            }))
        })
    }

    fn close(&self, session: String, voice: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            let Some(row) = self.get(&session, &voice) else {
                return Ok(false);
            };
            row.close("user_ended");
            Ok(true)
        })
    }

    fn claim(&self, ticket: VoiceTicket) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            let Some(row) = self.get(&ticket.session, &ticket.voice) else {
                return Ok(false);
            };
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            if !matches!(
                (access(), &row.login),
                (Access::Legacy, None) | (Access::Ticket, Some(_))
            ) {
                return Ok(false);
            }
            let claimed = row.admission.claim(
                row.live(),
                Instant::now() < row.ticket_until,
                ticket.origin.as_deref(),
                &ticket.ticket,
                |ticket| {
                    hmac::verify(
                        &row.ticket_key,
                        digest(&SHA256, ticket.as_bytes()).as_ref(),
                        row.ticket_tag.as_ref(),
                    )
                    .is_ok()
                },
            );
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            if claimed && let Some(login) = &row.login {
                if !login.is_media_owner().await {
                    row.close(LOGIN_ENDED);
                    return Ok(false);
                }
                return Ok(row.live() && Instant::now() < row.ticket_until);
            }
            Ok(claimed)
        })
    }
}

pub(super) struct Upgrade {
    sid: String,
    id: String,
    pub(super) accept: String,
    transport: OnUpgrade,
}

impl Upgrade {
    fn path(path: &str) -> Option<(&str, &str)> {
        path.strip_prefix(PATH_PREFIX)?
            .strip_suffix("/media")?
            .split_once(PATH_MARKER)
            .filter(|(sid, id)| !sid.contains('/') && !id.contains('/'))
    }

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    pub(super) fn identity_candidate(raw: &Request<Incoming>) -> bool {
        raw.method() == hyper::Method::GET
            && raw.uri().query().is_none()
            && raw.headers().contains_key(Header::Origin.name())
            && raw.headers().contains_key(Header::WebSocketProtocol.name())
            && Self::path(raw.uri().path()).is_some_and(|(sid, id)| is_uuid(sid) && is_uuid(id))
    }

    pub(super) fn prepare(raw: &mut Request<Incoming>) -> Result<Option<Self>, ApiError> {
        let Some((sid, id)) = Self::path(raw.uri().path()) else {
            return Ok(None);
        };
        let headers = raw.headers();
        let text = |header: Header| {
            headers
                .get(header.name())
                .and_then(|h| h.to_str().ok())
                .unwrap_or_default()
        };
        if raw.method() != hyper::Method::GET
            || !text(Header::Upgrade).eq_ignore_ascii_case("websocket")
            || !text(Header::Connection)
                .split(',')
                .any(|p| p.trim().eq_ignore_ascii_case("upgrade"))
            || !text(Header::WebSocketProtocol)
                .split(',')
                .any(|p| p.trim() == "vis-voice.v1")
        {
            return Ok(None);
        }
        // Reject ambiguous security-sensitive headers before the core can claim a ticket.
        let single = [
            Header::Origin,
            Header::Upgrade,
            Header::Connection,
            Header::WebSocketProtocol,
        ];
        if single.map(Header::name).into_iter().any(|name| {
            headers.get_all(name).iter().count() > 1
                || headers.get(name).is_some_and(|h| h.to_str().is_err())
        }) {
            return Err(refusal(400, "invalid_media"));
        }
        let accept = socket::accept(raw).ok_or_else(|| refusal(400, "invalid_media"))?;
        let (sid, id) = (sid.to_owned(), id.to_owned());
        Ok(Some(Self {
            sid,
            id,
            accept,
            transport: hyper::upgrade::on(raw),
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_gateway_core::ports::LiveReadiness;

    #[test]
    fn the_recognizer_gets_a_known_language_or_detects_it() {
        assert_eq!(asr_language("pl-pl").code(), Some("pl"));
        assert_eq!(asr_language("en").code(), Some("en"));
        assert_eq!(asr_language("uk"), SpeechLanguage::Detected);
        assert_eq!(asr_language("auto"), SpeechLanguage::Learned);
        assert_eq!(asr_language(""), SpeechLanguage::Learned);
    }

    #[tokio::test]
    async fn dictation_does_not_take_the_exclusive_conversation_slot() {
        let registry = Registry::default();
        for _ in 0..20 {
            let row = registry
                .start(LiveStart {
                    session: "session".into(),
                    kind: LiveKind::Dictation { title: None },
                    origin: None,
                    readiness: LiveReadiness::default(),
                })
                .await
                .unwrap();
            let id = row.voice_session_id.as_str().into();
            assert!(registry.close("session".into(), id).await.unwrap());
        }
    }

    #[tokio::test]
    async fn tickets_are_one_use_origin_bound_and_expire() {
        let registry = Registry::default();
        let start = || LiveStart {
            session: "session".into(),
            kind: LiveKind::Talk(LiveTalk {
                client_id: "client".into(),
                ..LiveTalk::default()
            }),
            origin: Some("https://example.test".into()),
            readiness: LiveReadiness {
                asr: true,
                tts: Some("pokka-local"),
                detector: true,
                ..LiveReadiness::default()
            },
        };
        let row = registry.start(start()).await.unwrap();
        assert!(row.capabilities.enabled && row.capabilities.available);
        assert_eq!(row.capabilities.engines.asr.sample_rate, 24_000);
        assert_eq!(row.capabilities.limits, row.limits);
        let voice = row.voice_session_id.as_str().to_owned();
        let raw = row.ticket.as_str();
        assert_eq!(registry.start(start()).await.unwrap_err().status, 409);
        let ticket = |session: &str, origin: Option<&str>, raw: &str| VoiceTicket {
            session: session.into(),
            voice: voice.clone(),
            ticket: raw.into(),
            origin: origin.map(str::to_owned),
        };
        let origin = Some("https://example.test");
        assert!(!registry.claim(ticket("other", origin, raw)).await.unwrap());
        assert!(!registry.claim(ticket("session", None, raw)).await.unwrap());
        assert!(
            !registry
                .claim(ticket("session", origin, "wrong"))
                .await
                .unwrap()
        );
        assert!(
            registry
                .claim(ticket("session", origin, raw))
                .await
                .unwrap()
        );
        assert!(
            !registry
                .claim(ticket("session", origin, raw))
                .await
                .unwrap()
        );
        let lease = registry.get("session", &voice).unwrap();
        lease.deadline.set(Instant::now());
        let snapshot = registry
            .snapshot("session".into(), voice)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(snapshot.state.capture, VoiceStateCapture::Off);
        assert_eq!(snapshot.state.capture_generation, 1);
        assert!(!json!(snapshot).to_string().contains(raw));
        assert!(registry.start(start()).await.is_ok());
    }
}
