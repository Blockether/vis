//! Own one in-page voice lease and admit speech through the normal turn port.

use crate::{
    inference::BrowserInference,
    ports::{BrowserClock, BrowserRandom},
};
use js_sys::{Function, Uint8Array};
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::BTreeMap,
    rc::Rc,
};
use vis_core::{
    ApiError, Body, Gateway,
    ports::{Clock, Inference, LiveReadiness, Random, SpeechWork},
    services::{ApiFuture, LiveStart, VoiceMedia, VoiceTicket},
    turns::{Call, Operation, Query},
    voice_pcm,
    voice_session::{Control, TicketAdmission, close_state, initial_state, parse_control},
};
use wasm_bindgen::JsValue;

const LEASE_MS: u64 = 15_000;
const RETENTION_MS: u64 = 300_000;
const MAX_SAMPLES: usize = 720_000;
const MIN_SAMPLES: usize = 2_880;
const WINDOW: usize = 96_000;
const ASR: &str = "parakeet-local";
const TTS: &str = "pocket-tts-local";

fn now() -> u64 {
    BrowserClock.monotonic_ms()
}

pub(crate) fn capabilities(readiness: &LiveReadiness) -> Value {
    let mut value = readiness.capabilities();
    value["engines"]["asr"]["engine"] = json!(ASR);
    value["profile"]["clients"] = json!(["browser_page"]);
    value["profile"]["playback_precision"] = json!("audio_buffer_end");
    if !(readiness.asr && readiness.tts) {
        let reason = json!("Prepare Parakeet and the Pocket Alba voice on this page.");
        value["reason"] = reason.clone();
        value["engines"]["reason"] = reason;
    }
    value
}

#[derive(Debug)]
struct Capture {
    id: u32,
    samples: Vec<i16>,
    next: usize,
}

#[derive(Debug)]
struct Lease {
    session: String,
    id: String,
    key: [u8; 32],
    tag: [u8; 32],
    ticket: TicketAdmission,
    deadline: Cell<u64>,
    closed: Cell<Option<u64>>,
    send: RefCell<Option<Function>>,
    state: RefCell<Value>,
    capabilities: Value,
    capture: RefCell<Option<Capture>>,
    last: Cell<Option<u32>>,
    pending: Cell<bool>,
    revision: Cell<u32>,
    receipts: RefCell<Vec<Value>>,
    output_muted: Cell<bool>,
    output: RefCell<Option<(u32, u32)>>,
    speaking: Cell<Option<u32>>,
}

impl Lease {
    fn live(&self) -> bool {
        self.closed.get().is_none() && self.deadline.get() > now()
    }
    fn counter(&self, field: &str) -> u32 {
        self.state.borrow()[field].as_u64().unwrap_or_default() as u32
    }
    fn event(&self, event: Value) {
        if let Some(send) = self.send.borrow().as_ref() {
            let _ = send.call1(&JsValue::UNDEFINED, &event.to_string().into());
        }
    }
    fn notice(&self) {
        self.event(json!({"type":"session.state","state":self.state.borrow().clone()}));
    }
    fn set(&self, key: &str, value: &str) {
        self.state.borrow_mut()[key] = json!(value);
    }
    fn fault(&self, code: &str, message: &str) {
        self.event(json!({"type":"error","code":code,"message":message,"fatal":false}));
    }
    fn close(&self, reason: &str) {
        if self.closed.get().is_some() {
            return;
        }
        self.closed.set(Some(now()));
        close_state(&mut self.state.borrow_mut());
        self.capture.borrow_mut().take();
        self.output.borrow_mut().take();
        self.speaking.set(None);
        self.event(json!({"type":"session.closed","reason":reason}));
        self.send.borrow_mut().take();
    }
    fn interrupt(&self) {
        let epoch = self.counter("output_epoch");
        self.state.borrow_mut()["output_epoch"] = json!(epoch.saturating_add(1));
        self.output.borrow_mut().take();
        self.speaking.set(None);
        self.set("output", "interrupted");
        // The page acknowledges only after it stops its audio source.
        self.event(json!({"type":"output.interrupted","output_epoch":epoch,"abort":"requested"}));
        self.notice();
    }
}

#[derive(Debug)]
pub(crate) struct BrowserVoice {
    models: BrowserInference,
    leases: RefCell<BTreeMap<String, Rc<Lease>>>,
}

impl BrowserVoice {
    pub(crate) fn new(models: BrowserInference) -> Self {
        Self {
            models,
            leases: RefCell::default(),
        }
    }

    fn find(&self, session: &str, voice: &str) -> Option<Rc<Lease>> {
        let row = self
            .leases
            .borrow()
            .get(voice)
            .filter(|row| row.session == session)
            .cloned()?;
        if !row.live() {
            row.close("lease_expired");
        }
        Some(row)
    }

    pub(crate) fn detach(&self, session: &str, voice: &str) {
        if let Some(row) = self.find(session, voice) {
            row.close("page_disconnected");
        }
    }

    pub(crate) fn attach(&self, token: VoiceTicket, send: Function) -> bool {
        let Some(row) = self.find(&token.session, &token.voice) else {
            return false;
        };
        if !row
            .ticket
            .claim(row.live(), row.live(), None, &token.ticket, |raw| {
                let tag = vis_codec::etag::hmac_sha256(&row.key, &[raw.as_bytes()]);
                tag.iter()
                    .zip(row.tag)
                    .fold(0, |diff, (a, b)| diff | (a ^ b))
                    == 0
            })
        {
            return false;
        }
        row.send.replace(Some(send));
        row.deadline.set(now() + LEASE_MS);
        row.event(json!({"type":"session.ready","state":row.state.borrow().clone(),"limits":LiveReadiness::limits(),"capabilities":row.capabilities}));
        true
    }

    pub(crate) async fn input(
        &self,
        gateway: &Gateway,
        session: &str,
        voice: &str,
        control: &str,
        bytes: Vec<u8>,
    ) {
        let Some(row) = self
            .find(session, voice)
            .filter(|row| row.live() && row.ticket.is_claimed())
        else {
            return;
        };
        if control.is_empty() {
            let Some((generation, id, offset, pcm)) = voice_pcm::decode(&bytes) else {
                row.close("invalid_media");
                return;
            };
            if generation != row.counter("capture_generation") {
                return;
            }
            let preview = {
                let mut capture = row.capture.borrow_mut();
                let Some(capture) = capture.as_mut() else {
                    return;
                };
                if capture.id != id
                    || capture.samples.len() != offset as usize
                    || capture.samples.len() + pcm.len() > MAX_SAMPLES
                {
                    row.fault(
                        "invalid_media",
                        "The PCM frame has an invalid offset or length.",
                    );
                    return;
                }
                capture.samples.extend(pcm);
                (capture.samples.len() >= capture.next && !row.pending.get()).then(|| {
                    capture.next *= 2;
                    capture.samples.clone()
                })
            };
            if let Some(pcm) = preview {
                let text = self.models.recognize(&pcm).await;
                let current = row
                    .capture
                    .borrow()
                    .as_ref()
                    .is_some_and(|capture| capture.id == id);
                if let Ok(text) = text
                    && current
                    && row.live()
                    && generation == row.counter("capture_generation")
                    && !text.trim().is_empty()
                    && text.chars().count() <= 4000
                {
                    row.revision.set(row.revision.get() + 1);
                    row.set("utterance", "provisional");
                    row.event(json!({"type":"transcript","utterance_id":id,"revision":row.revision.get(),"text":text,"final":false}));
                }
            }
            return;
        }
        if control.len() > 8_192 {
            row.close("invalid_control");
            return;
        }
        let Ok(control) = parse_control(control.as_bytes()) else {
            row.fault("invalid_control", "The media control is not valid.");
            return;
        };
        match control {
            Control::Heartbeat => row.deadline.set(now() + LEASE_MS),
            Control::EndSession => row.close("user_ended"),
            Control::MuteInput(muted) => {
                row.capture.borrow_mut().take();
                let next = row.counter("capture_generation").saturating_add(1);
                row.state.borrow_mut()["capture_generation"] = json!(next);
                row.set("capture", if muted { "muted" } else { "live" });
                row.set("utterance", "idle");
                row.notice();
            }
            Control::MuteOutput(muted) => {
                row.output_muted.set(muted);
                if muted {
                    row.interrupt();
                }
            }
            Control::Interrupt(epoch, _) if epoch == row.counter("output_epoch") => row.interrupt(),
            Control::Receipt(epoch, segment, played) if epoch == row.counter("output_epoch") => {
                if *row.output.borrow() == Some((segment, played)) {
                    row.output.borrow_mut().take();
                    row.speaking.set(None);
                    row.set("output", "drained");
                    row.event(json!({"type":"output.finished","output_epoch":epoch,"segment_id":segment,"sample_count":played}));
                    row.notice();
                }
            }
            Control::Start(generation, id)
                if generation == row.counter("capture_generation")
                    && row.state.borrow()["capture"] == "live"
                    && !row.pending.get()
                    && row.capture.borrow().is_none()
                    && row.last.get().is_none_or(|last| id > last) =>
            {
                row.last.set(Some(id));
                row.revision.set(0);
                row.capture.replace(Some(Capture {
                    id,
                    samples: Vec::new(),
                    next: WINDOW,
                }));
                row.set("utterance", "open");
                row.notice();
            }
            Control::End(generation, id)
                if generation == row.counter("capture_generation")
                    && row
                        .capture
                        .borrow()
                        .as_ref()
                        .is_some_and(|capture| capture.id == id) =>
            {
                let Some(capture) = row.capture.borrow_mut().take() else {
                    return;
                };
                row.pending.set(true);
                let admitted = self
                    .finish(gateway, &row, generation, id, &capture.samples)
                    .await;
                row.pending.set(false);
                if let Some((turn, epoch)) = admitted
                    && row.live()
                    && row.counter("output_epoch") == epoch
                    && !row.output_muted.get()
                {
                    if row.speaking.get().is_some() {
                        row.interrupt();
                    }
                    row.speaking.set(Some(id));
                    self.speak(gateway, &row, &turn, row.counter("output_epoch"), id)
                        .await;
                    if row.speaking.get() == Some(id) && row.output.borrow().is_none() {
                        row.speaking.set(None);
                    }
                }
            }
            _ => (),
        }
    }

    async fn finish(
        &self,
        gateway: &Gateway,
        row: &Lease,
        generation: u32,
        id: u32,
        pcm: &[i16],
    ) -> Option<(String, u32)> {
        let epoch = row.counter("output_epoch");
        let text = if pcm.len() >= MIN_SAMPLES {
            self.models.recognize(pcm).await
        } else {
            Ok(String::new())
        };
        if !row.live() || generation != row.counter("capture_generation") {
            return None;
        }
        let Ok(text) = text else {
            row.fault("asr_failed", "Local speech recognition failed.");
            return None;
        };
        let text = text.trim();
        if text.is_empty() {
            row.set("utterance", "rejected");
            row.event(json!({"type":"utterance.rejected","utterance_id":id,"reason":"no_speech"}));
            row.notice();
            return None;
        }
        if text.chars().count() > 4000 || row.receipts.borrow().len() >= 1024 {
            row.fault("session_limit", "The local voice session reached a limit.");
            return None;
        }
        let revision = row.revision.get() + 1;
        row.set("utterance", "final");
        row.notice();
        row.event(json!({"type":"transcript","utterance_id":id,"revision":revision,"text":text,"final":true}));
        let key = format!("voice/{}/{id}", row.id);
        let outcome = call(
            gateway,
            row,
            generation,
            json!({"request":text,"idempotency_key":key,
            "turn_features":{"voice_projection":true,"voice_segments":true}}),
        )
        .await;
        let Some((result, turn)) = outcome
            .as_ref()
            .and_then(|result| Some((result, result["turn_id"].as_str()?)))
        else {
            row.set("utterance", "rejected");
            row.fault(
                "admission_rejected",
                "The task was not admitted. Use the text conversation.",
            );
            row.notice();
            return None;
        };
        let status = if result["status"] == "queued" {
            "queued"
        } else {
            "running"
        };
        let receipt = json!({"voice_session_id":row.id,"utterance_id":id,"revision":revision,"text":text,
            "idempotency_key":key,"turn_id":turn,"status":status});
        row.receipts.borrow_mut().push(receipt);
        row.set("utterance", "admitted");
        row.set("agent", status);
        row.event(json!({"type":"utterance.admitted","utterance_id":id,"turn_id":turn,"idempotency_key":key,"status":status}));
        row.notice();
        Some((turn.into(), epoch))
    }

    async fn speak(&self, gateway: &Gateway, row: &Lease, turn: &str, epoch: u32, segment: u32) {
        for _ in 0..240 {
            if !row.live() || row.counter("output_epoch") != epoch || row.output_muted.get() {
                return;
            }
            let turn_row = gateway
                .services()
                .store
                .session_turn(row.session.clone(), turn.into())
                .await
                .ok()
                .flatten();
            if let Some(turn_row) = turn_row {
                if turn_row["status"] == "completed" {
                    let text: String = turn_row["content"]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .filter(|item| item["type"] == "prose")
                        .filter_map(|item| item["markdown"].as_str())
                        .flat_map(|text| text.chars().chain([' ']))
                        .take(400)
                        .collect();
                    row.set("agent", "terminal");
                    row.notice();
                    if text.trim().is_empty() {
                        return;
                    }
                    row.event(json!({"type":"speech.committed","output_epoch":epoch,"segment_id":segment,"turn_id":turn,
                        "text":text,"source":"final-prose"}));
                    row.set("output", "synthesizing");
                    row.notice();
                    let audio = self
                        .models
                        .synthesize(SpeechWork {
                            engine: TTS.into(),
                            voice: Some("alba".into()),
                            text,
                            seed: None,
                        })
                        .await;
                    if !row.live() || row.counter("output_epoch") != epoch || row.output_muted.get()
                    {
                        return;
                    }
                    if let Ok(audio) = audio
                        && audio.bytes.len() > 44
                        && audio.bytes.len() < 24_000 * 60 * 2 + 44
                    {
                        row.set("output", "playing");
                        row.output
                            .replace(Some((segment, (audio.bytes.len() as u32 - 44) / 2)));
                        row.notice();
                        if let Some(send) = row.send.borrow().as_ref() {
                            let meta = json!({"type":"local.audio","output_epoch":epoch,"segment_id":segment});
                            let _ = send.call2(
                                &JsValue::UNDEFINED,
                                &meta.to_string().into(),
                                &Uint8Array::from(audio.bytes.as_slice()),
                            );
                        }
                    } else {
                        row.fault("tts_failed", "The local speech output could not be played.");
                    }
                    return;
                }
                if matches!(
                    turn_row["status"].as_str(),
                    Some("failed" | "cancelled" | "interrupted")
                ) {
                    return;
                }
            }
            BrowserClock.sleep(500).await;
        }
    }
}

async fn call(gateway: &Gateway, row: &Lease, generation: u32, body: Value) -> Option<Value> {
    let service = gateway.services();
    let session = service
        .store
        .session_get(row.session.clone())
        .await
        .ok()
        .flatten()?;
    if session.session.archived_at.is_some()
        || !row.live()
        || generation != row.counter("capture_generation")
    {
        return None;
    }
    let response = service
        .turns
        .call(Call {
            op: Operation::Submit,
            session,
            turn_id: String::new(),
            body,
            query: Query::default(),
        })
        .await
        .ok()?;
    if !(200..300).contains(&response.status) {
        return None;
    }
    let Body::Bytes(bytes) = response.body else {
        return None;
    };
    serde_json::from_slice(&bytes).ok()
}

impl VoiceMedia for BrowserVoice {
    fn start(&self, start: LiveStart) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let error = |status, kind| {
                ApiError::new(status, kind, "Live voice is not available for this request")
            };
            if start.body["pocket_voice_id"]
                .as_str()
                .is_some_and(|id| id != "alba")
            {
                return Err(error(400, "invalid_request"));
            }
            let mut rows = self.leases.borrow_mut();
            for row in rows.values().filter(|row| !row.live()) {
                row.close("lease_expired");
            }
            rows.retain(|_, row| row.closed.get().is_none_or(|at| now() - at < RETENTION_MS));
            if rows.values().any(|row| row.live()) {
                return Err(error(409, "voice_busy"));
            }
            if rows.len() >= 16 {
                return Err(error(429, "voice_session_limit"));
            }
            let id = BrowserRandom
                .uuid()
                .ok_or_else(|| error(500, "voice_start_failed"))?;
            let mut raw = [0; 32];
            let mut key = [0; 32];
            if !(BrowserRandom.fill(&mut raw) && BrowserRandom.fill(&mut key)) {
                return Err(error(500, "voice_start_failed"));
            }
            let ticket = vis_codec::storage::base64_encode(&raw)
                .trim_end_matches('=')
                .replace('+', "-")
                .replace('/', "_");
            let state = initial_state(&id, start.body["muted"] == true);
            let session = start.session;
            let capabilities = capabilities(&start.readiness);
            let reply = json!({"voice_session_id":id,"client_id":start.body["client_id"],"ticket":ticket,
                "media_path":format!("/v1/sessions/{session}/voice/live/{id}/media"),"state":state,
                "limits":LiveReadiness::limits(),"capabilities":capabilities});
            rows.insert(
                id.clone(),
                Rc::new(Lease {
                    session,
                    id,
                    key,
                    tag: vis_codec::etag::hmac_sha256(&key, &[ticket.as_bytes()]),
                    // The Service Worker binds the lease to its issuing window. Fetch does
                    // not consistently expose an Origin header for same-origin requests.
                    ticket: TicketAdmission::new(None),
                    deadline: Cell::new(now() + LEASE_MS),
                    closed: Cell::default(),
                    send: RefCell::default(),
                    state: RefCell::new(state),
                    capabilities,
                    capture: RefCell::default(),
                    last: Cell::default(),
                    pending: Cell::default(),
                    revision: Cell::default(),
                    receipts: RefCell::default(),
                    output_muted: Cell::default(),
                    output: RefCell::default(),
                    speaking: Cell::default(),
                }),
            );
            Ok(reply)
        })
    }

    fn snapshot(&self, session: String, voice: String) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            Ok(self.find(&session, &voice).map(|row| json!({"state":row.state.borrow().clone(),"receipts":row.receipts.borrow().clone()})))
        })
    }

    fn close(&self, session: String, voice: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            Ok(self.find(&session, &voice).is_some_and(|row| {
                row.close("user_ended");
                true
            }))
        })
    }

    // Fetch cannot upgrade. Do not spend a page ticket on an HTTP request.
    fn claim(&self, _token: VoiceTicket) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }
}

// Keep the core response headers. This browser profile uses Parakeet, not VibeVoice ASR.
pub(crate) fn advertise(mut response: vis_core::Response) -> vis_core::Response {
    if let Body::Bytes(bytes) = &response.body
        && let Ok(value) = serde_json::from_slice::<Value>(bytes)
    {
        let readiness = LiveReadiness {
            asr: value["engines"]["asr"]["available"] == true,
            tts: value["engines"]["tts"]["available"] == true,
        };
        response.body = vis_core::Response::json(200, &capabilities(&readiness)).body;
        response.headers.remove("content-length");
    }
    response
}
