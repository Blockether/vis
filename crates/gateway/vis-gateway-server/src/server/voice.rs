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
use serde::Deserialize;
use std::{
    borrow::Cow,
    collections::BTreeMap,
    sync::{
        Arc, OnceLock,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use tokio::{sync::watch, task::JoinSet, time::Instant};
use vis_codec::lock::Lock;
use vis_codec::{base64::base64_encode, id::is_uuid};
use vis_contract::{
    foreign,
    voice::{
        VoiceLimits, VoiceLiveCapabilities, VoiceLiveStart, VoiceReceipt, VoiceSnapshot,
        VoiceState, VoiceStateCapture, VoiceStateOutput, VoiceStateUtterance,
    },
};
use vis_gateway_core::{
    ApiError, Gateway,
    ports::{ASR_LANGUAGES, LiveReadiness, Random, SpeechLanguage, SpeechSession},
    services::{ApiFuture, LiveStart, VoiceMedia, VoiceTicket},
    voice_session::{TicketAdmission, close_state, initial_state},
};

use super::NativeRandom;
use crate::store::NativeStore;

const LEASE: Duration = Duration::from_secs(15);
const RETENTION: Duration = Duration::from_secs(300);
const MAX_SESSIONS: usize = 16;
const PATH_PREFIX: &str = "/v1/sessions/";
const PATH_MARKER: &str = "/voice/live/";

/// The recognizer knows only the primary subtag. No tag and `auto` leave the choice to it.
fn asr_language(tag: &str) -> SpeechLanguage {
    match tag.split('-').next().unwrap_or_default() {
        "" | "auto" => SpeechLanguage::Learned,
        primary if ASR_LANGUAGES.contains(&primary) => SpeechLanguage::Named(primary.to_owned()),
        _ => SpeechLanguage::Detected,
    }
}

/// The body of a voice start. The route has checked it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Start<'a> {
    #[serde(deserialize_with = "foreign::flag")]
    dictation: Option<bool>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    title: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::flag")]
    muted: Option<bool>,
    /// The answer repeats it. A dictation has none.
    #[serde(borrow, deserialize_with = "foreign::text")]
    client_id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    asr_engine: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    tts_engine: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    language: Cow<'a, str>,
}

/// A provider engine named in the start body; local engine ids stay `None`.
fn provider_engine(id: Option<Cow<'_, str>>) -> Option<String> {
    id.filter(|id| vis_gateway_core::ports::remote_engine(id))
        .map(Cow::into_owned)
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
                if lease.dictation {
                    dictation::run(TokioIo::new(socket), lease, port).await;
                } else {
                    media::run(TokioIo::new(socket), lease, port, gateway, store, record).await;
                }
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

impl VoiceMedia for Registry {
    fn start(&self, request: LiveStart) -> ApiFuture<'_, VoiceLiveStart> {
        Box::pin(async move {
            self.prune();
            let mut rows = self.sessions.lock();
            let start: Start<'_> = foreign::view(&request.body);
            let dictation = start.dictation == Some(true);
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
            let failed = || refusal(500, "voice_start_failed");
            let id = NativeRandom.uuid().ok_or_else(failed)?;
            let mut raw = [0; 32];
            let mut secret = [0; 32];
            if !NativeRandom.fill(&mut raw) || !NativeRandom.fill(&mut secret) {
                return Err(failed());
            }
            let ticket = base64_encode(&raw)
                .trim_end_matches('=')
                .replace('+', "-")
                .replace('/', "_");
            let ticket_key = hmac::Key::new(hmac::HMAC_SHA256, &secret);
            let ticket_tag = hmac::sign(&ticket_key, digest(&SHA256, ticket.as_bytes()).as_ref());
            let until = Instant::now() + LEASE;
            let speaks = request.readiness.speaks(start.tts_engine.as_deref());
            let mut capabilities = request.readiness.capabilities();
            capabilities.engines.tts.available = speaks;
            let mut state = initial_state(&id, start.muted == Some(true));
            if !speaks {
                state.output = VoiceStateOutput::Muted;
            }
            let lease = Lease {
                dictation,
                dictation_title: start.title.map(Cow::into_owned),
                sid: request.session,
                id: id.clone(),
                ticket_key,
                ticket_tag,
                ticket_until: until,
                admission: TicketAdmission::new(request.origin),
                active: AtomicBool::new(false),
                deadline: Lock::new(until),
                closed: watch::channel(None).0,
                state: Lock::new(state),
                receipts: Lock::default(),
                capabilities,
                limits: LiveReadiness::limits(),
                asr_engine: provider_engine(start.asr_engine),
                tts_engine: provider_engine(start.tts_engine),
                speaks,
                language: asr_language(&start.language),
            };
            let created = VoiceLiveStart {
                voice_session_id: id.as_str().into(),
                client_id: start.client_id.into_owned(),
                media_path: format!("{PATH_PREFIX}{}{PATH_MARKER}{id}/media", lease.sid),
                ticket,
                state: lease.state(),
                limits: lease.limits,
                capabilities: lease.capabilities.clone(),
            };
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
            Ok(row.admission.claim(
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
            ))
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
    pub(super) fn prepare(raw: &mut Request<Incoming>) -> Result<Option<Self>, ApiError> {
        let path = raw.uri().path();
        let Some((sid, id)) = path
            .strip_prefix(PATH_PREFIX)
            .and_then(|path| path.strip_suffix("/media"))
            .and_then(|path| path.split_once(PATH_MARKER))
            .filter(|(sid, id)| !sid.contains('/') && !id.contains('/'))
        else {
            return Ok(None);
        };
        let headers = raw.headers();
        let header = |name| {
            headers
                .get(name)
                .and_then(|h| h.to_str().ok())
                .unwrap_or_default()
        };
        if raw.method() != hyper::Method::GET
            || !header("upgrade").eq_ignore_ascii_case("websocket")
            || !header("connection")
                .split(',')
                .any(|p| p.trim().eq_ignore_ascii_case("upgrade"))
            || !header("sec-websocket-protocol")
                .split(',')
                .any(|p| p.trim() == "vis-voice.v1")
        {
            return Ok(None);
        }
        // Reject ambiguous security-sensitive headers before the core can claim a ticket.
        if ["origin", "upgrade", "connection", "sec-websocket-protocol"]
            .into_iter()
            .any(|name| {
                headers.get_all(name).iter().count() > 1
                    || headers.get(name).is_some_and(|h| h.to_str().is_err())
            })
        {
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
                    body: json!({"dictation":true}),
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
            body: json!({"muted": false, "client_id": "client"}),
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
