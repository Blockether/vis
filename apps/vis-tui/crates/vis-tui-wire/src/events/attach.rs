use super::{Frames, activity::Receipts};
use crate::{
    Client, Error,
    model::{
        ATTACH_CONTROL_MAX_BYTES, ATTACH_MAX_SESSIONS, AttachEntry, AttachRequest, AttachResponse,
        StreamReadyPayload,
    },
};
use reqwest::{Method, Response, StatusCode};
use serde_json::Value;
use std::{collections::BTreeMap, time::Duration};
use tokio::{
    sync::{mpsc, watch},
    time::{Instant, sleep, timeout, timeout_at},
};

const IDLE_WAIT: Duration = Duration::from_secs(60);
const OPEN_WAIT: Duration = Duration::from_secs(30);

/// The tab token changes when a client replaces its session model.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Watch {
    pub session: String,
    pub token: u64,
    pub floor: Option<ReplayFloor>,
}

/// Epoch and cursor captured before the session baseline was read.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReplayFloor {
    pub epoch: String,
    pub cursor: u64,
}

impl ReplayFloor {
    pub fn from_snapshot(data: &Value) -> Option<Self> {
        let attach = &data["attach"];
        Some(Self {
            epoch: attach["epoch"].as_str()?.into(),
            cursor: attach["cursor"].as_u64()?,
        })
    }
}

/// A local subscription generation. It does not contain the stream capability.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Stamp {
    pub stream: u64,
    pub attach: u64,
    pub token: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Ack {
    pub session: String,
    pub stamp: Stamp,
    pub seq: Option<u64>,
    pub resume: ResumeStatus,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ResumeStatus {
    Unchanged,
    Ready,
    Blocked,
    /// A known gap needs a cold snapshot unless a read proves it first.
    Recover,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Signal {
    Connected,
    Disconnected,
    Missing(Watch),
    NotLive(Watch),
    Blocked(&'static str),
    Fleet(Value),
    Session {
        stamp: Stamp,
        frame: Value,
        recovery: bool,
    },
}

#[derive(Default)]
struct Resume {
    epoch: String,
    seq: Option<u64>,
    ready: bool,
    blocked_at: Option<u64>,
    stamp: Option<Stamp>,
    delivered: u64,
}

#[derive(Clone, Copy)]
struct Active {
    stamp: Stamp,
    delivered: u64,
}

struct Attempt {
    stamp: Stamp,
    sent: Instant,
    deadline: Option<Instant>,
    possible_before: bool,
    recovery: bool,
}

#[derive(Default)]
struct Remote {
    token: u64,
    wanted: bool,
    possible: bool,
    live: bool,
    missing: bool,
    boundary: u64,
    active: Option<Active>,
    attempt: Option<Attempt>,
    retry: Option<Instant>,
    recover: Option<Instant>,
    retry_recovery: bool,
    failures: u32,
    unknowns: u32,
    misses: u32,
}

#[derive(Clone, Copy)]
enum Failure {
    Refused,
    Unknown,
    Timeout,
    Deadline,
}

impl Failure {
    fn refused(self) -> bool {
        matches!(self, Self::Refused)
    }
}

fn backoff(failures: u32) -> Duration {
    Duration::from_millis((250 << failures.min(5)).min(5000))
}

fn snapshot_wait(unknowns: u32) -> Duration {
    Duration::from_secs(if unknowns == 0 { 70 } else { 120 })
}

impl Remote {
    fn mark_not_live(&mut self, sid: &str) -> Signal {
        self.live = false;
        Signal::NotLive(Watch {
            session: sid.into(),
            token: self.token,
            floor: None,
        })
    }

    fn fail(&mut self, now: Instant, failure: Failure) {
        let pending = self.attempt.as_mut().expect("an attempt failed");
        pending.deadline = None;
        self.misses = if matches!(failure, Failure::Deadline) {
            self.misses + 1
        } else {
            0
        };
        self.unknowns = if failure.refused() {
            0
        } else {
            self.unknowns.saturating_add(1)
        };
        let mut due = now + backoff(self.failures);
        if matches!(failure, Failure::Timeout) {
            due = due.max(pending.sent + snapshot_wait(self.unknowns));
        }
        self.retry_recovery = failure.refused() && pending.recovery && self.live;
        if failure.refused() {
            self.possible = pending.possible_before;
            self.attempt = None;
        }
        self.failures = self.failures.saturating_add(1);
        self.retry = Some(due);
    }
}

struct Feed {
    generation: u64,
    next_id: u64,
    limit: usize,
    remote: BTreeMap<String, Remote>,
    forms: Receipts,
    epoch: Option<String>,
    detach_retry: Option<Instant>,
    detach_failures: u32,
    proved: bool,
}

type Held = BTreeMap<(String, u64), Resume>;

impl Feed {
    fn new(generation: u64, limit: usize) -> Self {
        Self {
            generation,
            next_id: 0,
            limit: limit.min(ATTACH_MAX_SESSIONS),
            remote: BTreeMap::new(),
            forms: Receipts::default(),
            epoch: None,
            detach_retry: None,
            detach_failures: 0,
            proved: false,
        }
    }

    fn observe(&mut self, wanted: &[Watch], held: &mut Held, now: Instant) {
        held.retain(|(session, token), _| {
            wanted
                .iter()
                .any(|w| w.session == *session && w.token == *token)
        });
        let wanted = &wanted[..wanted.len().min(self.limit)];
        self.remote.retain(|sid, remote| {
            if !wanted.iter().any(|w| w.session == *sid) {
                remote.wanted = false;
                remote.attempt = None;
                remote.retry = None;
                remote.recover = None;
                remote.live = false;
                self.forms.forget(sid);
                return remote.possible;
            }
            true
        });
        for w in wanted {
            if let Some(floor) = &w.floor {
                held.entry((w.session.clone(), w.token))
                    .or_insert_with(|| Resume {
                        epoch: floor.epoch.clone(),
                        seq: Some(floor.cursor),
                        ready: true,
                        ..Resume::default()
                    });
            }
            let remote = self.remote.entry(w.session.clone()).or_default();
            if !remote.wanted || remote.token != w.token {
                remote.wanted = true;
                remote.token = w.token;
                remote.live = false;
                remote.missing = false;
                remote.attempt = None;
                remote.retry = Some(now);
                remote.recover = None;
                remote.retry_recovery = false;
                remote.failures = 0;
                remote.unknowns = 0;
                remote.misses = 0;
            }
        }
    }

    #[cfg(test)]
    fn plan(&mut self, wanted: &[Watch], held: &mut Held) -> AttachRequest {
        let now = Instant::now();
        self.observe(wanted, held, now);
        self.plan_at(wanted, held, now)
    }

    fn plan_at(&mut self, wanted: &[Watch], held: &Held, now: Instant) -> AttachRequest {
        let ready = |r: &Remote| r.wanted && r.retry.or(r.recover).is_some_and(|due| due <= now);
        let detach = if self.detach_retry.is_none_or(|due| due <= now) {
            self.remote
                .iter()
                .filter(|(_, r)| !r.wanted && r.possible)
                .map(|(sid, _)| sid.clone())
                .collect::<Vec<_>>()
        } else {
            Vec::new()
        };
        // Healthy watches and detaches do not wait behind unknown watches.
        // A failed batch splits into one request for each unproved session.
        let ordinary = self.remote.values().any(|r| ready(r) && r.unknowns == 0);
        let alone = if ordinary || !detach.is_empty() {
            None
        } else {
            self.remote
                .iter()
                .filter(|(_, r)| ready(r) && r.unknowns > 0)
                .min_by_key(|(_, r)| r.retry)
                .map(|(sid, _)| sid.clone())
        };
        let mut attach = Vec::new();
        for w in wanted.iter().take(self.limit) {
            let Some(remote) = self.remote.get_mut(&w.session) else {
                continue;
            };
            if !ready(remote) || (remote.unknowns > 0 && alone.as_ref() != Some(&w.session)) {
                continue;
            }
            self.next_id += 1;
            let stamp = Stamp {
                stream: self.generation,
                attach: self.next_id,
                token: w.token,
            };
            let resume = held
                .get(&(w.session.clone(), w.token))
                .filter(|r| r.ready && r.seq.is_some());
            attach.push(AttachEntry {
                session_id: w.session.clone(),
                attach_id: stamp.attach,
                after: resume.and_then(|r| r.seq),
                epoch: resume.map(|r| r.epoch.clone()),
            });
            remote.attempt = Some(Attempt {
                stamp,
                sent: now,
                deadline: Some(now + snapshot_wait(remote.unknowns)),
                possible_before: remote.possible,
                recovery: remote.recover.is_some() || remote.retry_recovery,
            });
            remote.possible = true;
            remote.retry = None;
            remote.recover = None;
            remote.retry_recovery = false;
        }
        AttachRequest {
            attach: Some(attach),
            detach: Some(detach),
        }
    }

    fn due(&self, pending: bool, stopped: bool) -> Option<Instant> {
        if stopped {
            return None;
        }
        let mut due = if !pending && self.remote.values().any(|r| !r.wanted && r.possible) {
            Some(self.detach_retry.unwrap_or_else(Instant::now))
        } else {
            None
        };
        for remote in self.remote.values().filter(|r| r.wanted) {
            for next in [
                remote.attempt.as_ref().and_then(|p| p.deadline),
                (!pending)
                    .then_some(remote.retry.or(remote.recover))
                    .flatten(),
            ]
            .into_iter()
            .flatten()
            {
                due = Some(due.map_or(next, |old| old.min(next)));
            }
        }
        due
    }

    fn expire(&mut self, now: Instant, signals: &mut Vec<Signal>) -> bool {
        let mut reopen = false;
        for (sid, remote) in self.remote.iter_mut().filter(|(_, r)| r.wanted) {
            if remote
                .attempt
                .as_ref()
                .and_then(|p| p.deadline)
                .is_some_and(|end| end <= now)
            {
                remote.fail(now, Failure::Deadline);
                signals.push(remote.mark_not_live(sid));
                reopen |= remote.misses >= 3;
            }
        }
        reopen
    }

    fn finish(&mut self, plan: &AttachRequest, result: Control, now: Instant) -> Vec<Signal> {
        let mut signals = Vec::new();
        if let Some(detach) = plan.detach.as_ref().filter(|batch| !batch.is_empty()) {
            if matches!(result, Control::Accepted(_)) {
                for sid in detach {
                    if let Some(remote) = self.remote.get_mut(sid) {
                        remote.possible = false;
                        remote.active = None;
                    }
                }
                self.detach_retry = None;
                self.detach_failures = 0;
            } else {
                self.detach_retry = Some(now + backoff(self.detach_failures));
                self.detach_failures = self.detach_failures.saturating_add(1);
            }
        }
        for entry in plan.attach.iter().flatten() {
            let sid = &entry.session_id;
            let Some(remote) = self.remote.get_mut(sid) else {
                continue;
            };
            if remote
                .attempt
                .as_ref()
                .is_none_or(|p| p.stamp.attach != entry.attach_id)
            {
                continue; // Snapshot proof, or the watch was retired or replaced.
            }
            match &result {
                Control::Accepted(missing) if missing.contains(sid) => {
                    remote.possible = false;
                    remote.active = None;
                    remote.attempt = None;
                    remote.retry = None;
                    remote.recover = None;
                    remote.live = false;
                    remote.missing = true;
                    signals.push(Signal::Missing(Watch {
                        session: sid.clone(),
                        token: remote.token,
                        floor: None,
                    }));
                }
                Control::Failed(failure) => {
                    remote.fail(now, *failure);
                    if !failure.refused() || !remote.live {
                        signals.push(remote.mark_not_live(sid));
                    }
                }
                _ => {}
            }
        }
        signals
    }

    fn acknowledge(&mut self, ack: Ack, held: &mut Held) {
        let Some(resume) = held
            .get_mut(&(ack.session.clone(), ack.stamp.token))
            .filter(|resume| resume.stamp == Some(ack.stamp))
        else {
            return;
        };
        if ack.seq.is_some_and(|seq| seq <= resume.delivered) {
            resume.seq = resume.seq.max(ack.seq);
        }
        let remote = self
            .remote
            .get_mut(&ack.session)
            .filter(|r| r.active.is_some_and(|a| a.stamp == ack.stamp));
        match ack.resume {
            ResumeStatus::Unchanged => {}
            ResumeStatus::Ready => {
                if resume.blocked_at.is_none_or(|blocked| {
                    ack.seq
                        .is_some_and(|seq| seq >= blocked && seq <= resume.delivered)
                }) {
                    resume.ready = true;
                    resume.blocked_at = None;
                    if let Some(remote) = remote {
                        self.proved |= remote.wanted && resume.seq.is_some();
                        remote.recover = None;
                        if remote.retry_recovery {
                            remote.retry = None;
                            remote.retry_recovery = false;
                        }
                    }
                }
            }
            ResumeStatus::Blocked => resume.ready = false,
            ResumeStatus::Recover => {
                resume.ready = false;
                if let Some(remote) =
                    remote.filter(|r| r.wanted && r.attempt.is_none() && r.retry.is_none())
                {
                    remote
                        .recover
                        .get_or_insert_with(|| Instant::now() + backoff(0));
                }
            }
        }
    }

    fn frame(&mut self, mut frame: Value, held: &mut Held) -> Option<Signal> {
        if frame["scope"] == "fleet" {
            return Some(Signal::Fleet(frame));
        }
        let sid = frame["session_id"].as_str()?.to_owned();
        let remote = self
            .remote
            .get_mut(&sid)
            .filter(|r| r.wanted && !r.missing)?;
        let kind = frame["type"].as_str()?;
        let id = frame["attach_id"].as_u64();
        let mut recovery = false;
        let stamp = if kind == "session.attached" {
            let id = id?;
            let active_id = remote.active.map_or(0, |a| a.stamp.attach);
            if id <= active_id || id < remote.boundary {
                return None;
            }
            let delivered = frame["seq"].as_u64()?;
            let epoch = frame["epoch"].as_str()?.to_owned();
            if self
                .epoch
                .as_ref()
                .is_some_and(|expected| *expected != epoch)
            {
                return None;
            }
            let reset = frame["reset"].as_bool()?;
            if reset == frame["missed"].is_array() || frame.get("turn").is_none() {
                return None;
            }
            let Some(pending) = remote.attempt.as_ref().filter(|p| p.stamp.attach == id) else {
                remote.boundary = id;
                return remote.active.is_some().then(|| remote.mark_not_live(&sid));
            };
            let stamp = pending.stamp;
            recovery = pending.recovery;
            let key = (sid.clone(), stamp.token);
            let applied = held
                .get(&key)
                .filter(|old| old.epoch == epoch)
                .and_then(|old| old.seq);
            if let Some(missed) = frame.get_mut("missed").and_then(Value::as_array_mut) {
                missed.retain(|item| {
                    item["seq"]
                        .as_u64()
                        .is_none_or(|seq| applied.is_none_or(|old| seq > old))
                });
            }
            let blocked_at = frame["missed"]
                .as_array()
                .into_iter()
                .flatten()
                .filter(|item| item["type"] == "event.elided")
                .filter_map(|item| item["seq"].as_u64())
                .max();
            self.forms.forget(&sid);
            held.insert(
                key,
                Resume {
                    epoch,
                    seq: if reset { None } else { applied },
                    ready: !reset && blocked_at.is_none(),
                    blocked_at,
                    stamp: Some(stamp),
                    delivered,
                },
            );
            remote.active = Some(Active { stamp, delivered });
            remote.attempt = None;
            remote.retry = None;
            remote.boundary = id;
            remote.live = true;
            remote.failures = 0;
            remote.misses = 0;
            remote.unknowns = 0;
            if let Some(frames) = frame["turn"]
                .get_mut("frames")
                .and_then(Value::as_array_mut)
            {
                for seed in frames {
                    self.forms.decode(seed);
                }
            }
            stamp
        } else if kind == "session.deleted" {
            if remote.boundary > remote.active.map_or(0, |a| a.stamp.attach) {
                return None;
            }
            remote
                .attempt
                .as_ref()
                .map(|p| p.stamp)
                .or(remote.active.map(|a| a.stamp))?
        } else {
            let active = remote.active.as_mut()?;
            if remote.boundary > active.stamp.attach {
                return None;
            }
            if kind == "session.detail" {
                if id != Some(active.stamp.attach) {
                    return None;
                }
            } else {
                let seq = frame["seq"].as_u64()?;
                if seq <= active.delivered {
                    return None;
                }
                active.delivered = seq;
                if let Some(resume) = held.get_mut(&(sid.clone(), active.stamp.token)) {
                    resume.delivered = seq;
                    if kind == "event.elided" {
                        resume.ready = false;
                        resume.blocked_at = Some(seq);
                    }
                }
                self.forms.decode(&mut frame);
            }
            active.stamp
        };
        Some(Signal::Session {
            stamp,
            frame,
            recovery,
        })
    }
}

const AUTH: &str = "The gateway refused authentication. Check the gateway token and permissions.";
const UPGRADE: &str = "The gateway protocol is incompatible. Update Vis and the gateway.";

fn blocked(status: StatusCode) -> Option<&'static str> {
    match status.as_u16() {
        401 | 403 => Some(AUTH),
        426 => Some(UPGRADE),
        _ => None,
    }
}

enum Control {
    Accepted(Vec<String>),
    Failed(Failure),
    Reopen,
    Blocked(&'static str),
}

/// Run one fleet and session stream. Tab changes send controls, not new GETs.
pub async fn run(
    client: &Client,
    mut wanted: watch::Receiver<Vec<Watch>>,
    mut ack: mpsc::UnboundedReceiver<Ack>,
    mut resync: watch::Receiver<u64>,
    out: mpsc::Sender<Signal>,
) {
    let mut held = Held::new();
    let mut feed = Feed::new(0, ATTACH_MAX_SESSIONS);
    let mut generation = 0;
    let mut attempt = 0;
    loop {
        generation += 1;
        let result = tokio::select! {
            () = out.closed() => return,
            result = one_feed(client, generation, &mut feed, &mut wanted, &mut ack, &mut held, &out, &mut resync) => result,
        };
        if out.send(Signal::Disconnected).await.is_err() {
            return;
        }
        let block = match result {
            Err(Error::Status { status, .. }) => blocked(status),
            Err(Error::Protocol) => Some(UPGRADE),
            _ => None,
        };
        if let Some(message) = block {
            resync.borrow_and_update();
            if out.send(Signal::Blocked(message)).await.is_err() {
                return;
            }
            loop {
                tokio::select! {
                    () = out.closed() => return,
                    update = resync.changed() => { if update.is_err() { return; } break; }
                    applied = ack.recv() => match applied {
                        Some(applied) => feed.acknowledge(applied, &mut held),
                        None => return,
                    },
                }
            }
        }
        while let Ok(applied) = ack.try_recv() {
            feed.acknowledge(applied, &mut held);
        }
        if feed.generation == generation && feed.proved {
            attempt = 0;
        }
        let delay = sleep(backoff(attempt));
        tokio::pin!(delay);
        loop {
            tokio::select! {
                () = out.closed() => return,
                () = &mut delay => break,
                applied = ack.recv() => match applied {
                    Some(applied) => feed.acknowledge(applied, &mut held),
                    None => return,
                },
            }
        }
        attempt = if feed.generation == generation && feed.proved {
            1
        } else {
            (attempt + 1).min(5)
        };
    }
}

#[allow(clippy::too_many_arguments)]
async fn one_feed(
    client: &Client,
    generation: u64,
    feed: &mut Feed,
    wanted: &mut watch::Receiver<Vec<Watch>>,
    ack: &mut mpsc::UnboundedReceiver<Ack>,
    held: &mut Held,
    out: &mpsc::Sender<Signal>,
    resync: &mut watch::Receiver<u64>,
) -> Result<(), Error> {
    client.ensure_lease().await?;
    let req = client
        .request(Method::GET, "/v1/attach")
        .header("Accept", "text/event-stream")
        .query(&[
            ("fleet", "true"),
            ("app_patches", "elided"),
            ("app_opens", "summary"),
        ]);
    let response = timeout(OPEN_WAIT, client.raw(req))
        .await
        .map_err(|_| Error::Unavailable)??;
    if response.status() != StatusCode::OK {
        let status = response.status();
        return Err(
            blocked(status).map_or(Error::Unavailable, |message| Error::Status {
                status,
                code: None,
                message: message.into(),
            }),
        );
    }
    // A restarted gateway can accept HTTP but close this SSE before stream.ready.
    if client.forget_unknown_lease(&response) {
        return Err(Error::Unavailable);
    }
    let mut reader = Reader::new(response);
    let ready = timeout(OPEN_WAIT, reader.next())
        .await
        .map_err(|_| Error::Unavailable)??;
    if ready["type"] != "stream.ready" {
        return Err(Error::Decode);
    }
    let ready: StreamReadyPayload = serde_json::from_value(ready).map_err(|_| Error::Decode)?;
    if ready.stream_id.is_empty() || ready.epoch.is_empty() || ready.max_sessions <= 0 {
        return Err(Error::Decode);
    }
    let limit = usize::try_from(ready.max_sessions).map_err(|_| Error::Decode)?;
    out.send(Signal::Connected)
        .await
        .map_err(|_| Error::Unavailable)?;
    // Keep acknowledgments from the previous stream until the next is ready.
    while let Ok(applied) = ack.try_recv() {
        feed.acknowledge(applied, held);
    }
    *feed = Feed::new(generation, limit);
    feed.epoch = Some(ready.epoch);
    let mut pending = None;
    let mut stopped = false;
    let mut reading = true;
    resync.borrow_and_update();
    let result = loop {
        let now = Instant::now();
        let current = wanted.borrow_and_update().clone();
        feed.observe(&current, held, now);
        while let Ok(applied) = ack.try_recv() {
            feed.acknowledge(applied, held);
        }
        if !stopped {
            let mut notices = Vec::new();
            let reopen = feed.expire(now, &mut notices);
            for signal in notices {
                out.send(signal).await.map_err(|_| Error::Unavailable)?;
            }
            if reopen {
                break Err(Error::Unavailable);
            }
            if pending.is_none() {
                let plan = feed.plan_at(&current, held, now);
                if plan.attach.as_ref().is_some_and(|v| !v.is_empty())
                    || plan.detach.as_ref().is_some_and(|v| !v.is_empty())
                {
                    pending = Some(Box::pin(control(client, &ready.stream_id, plan)));
                }
            }
        }
        let due = feed.due(pending.is_some(), stopped);
        tokio::select! {
            applied = ack.recv() => match applied {
                Some(applied) => feed.acknowledge(applied, held),
                None => break Ok(()),
            },
            update = wanted.changed() => { if update.is_err() { break Ok(()); } },
            update = resync.changed() => {
                if update.is_err() { break Ok(()); }
                if stopped { break Err(Error::Unavailable); }
            },
            () = async { tokio::time::sleep_until(due.unwrap()).await }, if due.is_some() => {},
            reply = async { pending.as_mut().unwrap().await }, if pending.is_some() => {
                pending = None;
                let (plan, result) = reply;
                match result {
                    Control::Reopen => break Err(Error::Unavailable),
                    Control::Blocked(message) => {
                        stopped = true;
                        resync.borrow_and_update();
                        for (sid, remote) in feed.remote.iter_mut().filter(|(_, r)| r.wanted) {
                            out.send(remote.mark_not_live(sid)).await.map_err(|_| Error::Unavailable)?;
                        }
                        out.send(Signal::Blocked(message)).await.map_err(|_| Error::Unavailable)?;
                    }
                    _ => {
                        for signal in feed.finish(&plan, result, Instant::now()) {
                            out.send(signal).await.map_err(|_| Error::Unavailable)?;
                        }
                    }
                }
            },
            frame = reader.next(), if reading => {
                let frame = match frame {
                    Ok(frame) => frame,
                    Err(_) if stopped => { reading = false; continue; }
                    Err(err) => break Err(err),
                };
                if let Some(signal) = feed.frame(frame, held) && out.send(signal).await.is_err() {
                    break Ok(());
                }
            },
        }
    };
    while let Ok(applied) = ack.try_recv() {
        feed.acknowledge(applied, held);
    }
    result
}

async fn control(
    client: &Client,
    stream_id: &str,
    plan: AttachRequest,
) -> (AttachRequest, Control) {
    let result = match serde_json::to_vec(&plan) {
        Ok(body) if body.len() <= ATTACH_CONTROL_MAX_BYTES => post(client, stream_id, body).await,
        _ => Control::Failed(Failure::Refused),
    };
    (plan, result)
}

async fn post(client: &Client, stream_id: &str, body: Vec<u8>) -> Control {
    let req = client
        .request(
            Method::POST,
            &format!("/v1/attach/{}", crate::client::encoded(stream_id)),
        )
        .header("Content-Type", "application/json")
        .timeout(OPEN_WAIT)
        .body(body);
    let response = match req.send().await {
        Ok(response) => response,
        Err(err) if err.is_timeout() => return Control::Failed(Failure::Timeout),
        Err(_) => return Control::Failed(Failure::Unknown),
    };
    let status = response.status();
    if let Some(message) = blocked(status) {
        return Control::Blocked(message);
    }
    match status.as_u16() {
        400 | 409 | 413 => Control::Failed(Failure::Refused),
        404 => Control::Reopen,
        // An incomplete reply is an unknown delivery, not a complete 2xx
        // that counts against the stream's snapshot deadline.
        _ if status.is_success() => match response.json::<AttachResponse>().await {
            Ok(reply) => Control::Accepted(reply.missing),
            Err(err) if err.is_timeout() => Control::Failed(Failure::Timeout),
            Err(_) => Control::Failed(Failure::Unknown),
        },
        _ => Control::Failed(Failure::Unknown),
    }
}

struct Reader {
    response: Response,
    bytes: Vec<u8>,
    index: usize,
    frames: Frames,
    idle: Instant,
}

impl Reader {
    fn new(response: Response) -> Self {
        Self {
            response,
            bytes: Vec::new(),
            index: 0,
            frames: Frames::default(),
            idle: Instant::now() + IDLE_WAIT,
        }
    }

    async fn next(&mut self) -> Result<Value, Error> {
        loop {
            while let Some(&byte) = self.bytes.get(self.index) {
                self.index += 1;
                if let Some(frame) = self.frames.push(byte) {
                    return Ok(frame);
                }
            }
            let chunk = timeout_at(self.idle, self.response.chunk())
                .await
                .map_err(|_| Error::Unavailable)?
                .map_err(|_| Error::Unavailable)?
                .ok_or(Error::Unavailable)?;
            self.bytes = chunk.to_vec();
            self.index = 0;
            self.idle = Instant::now() + IDLE_WAIT;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    const SID: &str = "5adc5b34-3731-47af-8284-f8e1de11c426";
    const OTHER: &str = "a43e2fd6-ecf0-4202-8aca-dbfc0e447496";

    fn tab(id: &str, token: u64) -> Watch {
        Watch {
            session: id.into(),
            token,
            floor: None,
        }
    }

    #[test]
    fn first_attach_uses_the_pre_read_floor() {
        let mut feed = Feed::new(1, 1);
        let mut held = Held::new();
        let tab = Watch {
            floor: Some(ReplayFloor {
                epoch: "e".into(),
                cursor: 7,
            }),
            ..tab(SID, 1)
        };
        let plan = feed.plan(&[tab], &mut held).attach.unwrap();
        assert_eq!(plan[0].after, Some(7));
        assert_eq!(plan[0].epoch.as_deref(), Some("e"));
    }

    #[tokio::test]
    async fn missing_stream_reopens_one_stream_with_the_last_applied_sequence() {
        run_control_reconnect("404 Not Found", None).await;
    }

    #[tokio::test]
    async fn clears_the_access_stop_on_explicit_resync_and_attaches_again() {
        for (status, message) in [
            ("401 Unauthorized", AUTH),
            ("403 Forbidden", AUTH),
            ("426 Upgrade Required", UPGRADE),
        ] {
            run_control_reconnect(status, Some(message)).await;
        }
    }

    async fn run_control_reconnect(status: &str, stop: Option<&'static str>) {
        use crate::{
            Target,
            model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL},
        };
        use std::path::PathBuf;
        use tokio::{
            io::{AsyncReadExt, AsyncWriteExt},
            net::{TcpListener, TcpStream},
        };

        async fn accept(server: &TcpListener, prefix: &str) -> (TcpStream, Value) {
            let (mut socket, _) = server.accept().await.unwrap();
            let mut headers = Vec::new();
            while !headers.ends_with(b"\r\n\r\n") {
                headers.push(socket.read_u8().await.unwrap());
            }
            let headers = String::from_utf8(headers).unwrap();
            assert!(headers.starts_with(prefix), "{headers}");
            let length = headers
                .lines()
                .find_map(|line| {
                    let (name, value) = line.split_once(':')?;
                    name.eq_ignore_ascii_case("content-length")
                        .then(|| value.trim().parse::<usize>().unwrap())
                })
                .unwrap_or(0);
            let mut body = vec![0; length];
            socket.read_exact(&mut body).await.unwrap();
            let body = if body.is_empty() {
                Value::Null
            } else {
                serde_json::from_slice(&body).unwrap()
            };
            (socket, body)
        }

        async fn reply(mut socket: TcpStream, status: &str, body: Value) {
            let body = body.to_string();
            let reply = format!(
                "HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
                body.len()
            );
            socket.write_all(reply.as_bytes()).await.unwrap();
        }

        async fn frame(socket: &mut TcpStream, data: Value) {
            let record = format!("data: {data}\n\n");
            let chunk = format!("{:x}\r\n{record}\r\n", record.len());
            socket.write_all(chunk.as_bytes()).await.unwrap();
        }

        async fn stream(server: &TcpListener, id: &str) -> TcpStream {
            let (mut socket, _) = accept(
                server,
                "GET /v1/attach?fleet=true&app_patches=elided&app_opens=summary ",
            )
            .await;
            socket.write_all(b"HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n").await.unwrap();
            frame(
                &mut socket,
                json!({"type":"stream.ready","epoch":"example", "stream_id":id,"server_time_ms":0,"max_sessions":32}),
            )
            .await;
            socket
        }

        let server = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = server.local_addr().unwrap().to_string();
        let target =
            Target::resolve(Some(&address), Some("fixture"), None, PathBuf::new()).unwrap();
        let (tabs, wanted) = watch::channel(vec![tab(SID, 1)]);
        let (ack_tx, ack) = mpsc::unbounded_channel();
        let (out, mut rx) = mpsc::channel(16);
        let (change, changed) = tokio::sync::oneshot::channel();
        let (resync, retry) = watch::channel(0);
        let (quiet, quiet_done) = tokio::sync::oneshot::channel();
        let mock = async {
            let (health, _) = accept(&server, "GET /healthz ").await;
            reply(health, "200 OK", json!({"status":"ok","id":"fixture","protocol":{"protocol":PROTOCOL,"min_client":MIN_CLIENT_PROTOCOL,"min_gateway":MIN_GATEWAY_PROTOCOL,"version":null,"build":null}})).await;
            let (lease, _) = accept(&server, "POST /v1/clients ").await;
            reply(
                lease,
                "200 OK",
                json!({"client_id":"fixture-client","status":{"status":"running"}}),
            )
            .await;
            let mut first = stream(&server, "fixture-first").await;
            let (control, plan) = accept(&server, "POST /v1/attach/fixture-first ").await;
            assert_eq!(
                plan,
                json!({"attach":[{"session_id":SID,"attach_id":1}],"detach":[]})
            );
            frame(&mut first, json!({"type":"session.attached","attach_id":1,"session_id":SID,"epoch":"example","seq":5,"reset":true,"turn":null})).await;
            reply(
                control,
                "200 OK",
                json!({"attached":[{"session_id":SID,"attach_id":1}],"detached":[],"missing":[]}),
            )
            .await;
            changed.await.unwrap();
            let (control, plan) = accept(&server, "POST /v1/attach/fixture-first ").await;
            assert_eq!(
                plan,
                json!({"attach":[{"session_id":OTHER,"attach_id":2}],"detach":[]})
            );
            reply(control, status, json!({})).await;
            if stop.is_some() {
                assert!(
                    timeout(Duration::from_millis(300), server.accept())
                        .await
                        .is_err(),
                    "no automatic retry after an access stop"
                );
                quiet.send(()).unwrap();
            }
            let _next = stream(&server, "fixture-next").await;
            let (control, plan) = accept(&server, "POST /v1/attach/fixture-next ").await;
            assert_eq!(
                plan,
                json!({"attach":[{"session_id":SID,"attach_id":1,"epoch":"example","after":5},{"session_id":OTHER,"attach_id":2}],"detach":[]})
            );
            reply(
                control,
                "200 OK",
                json!({"attached":[{"session_id":SID,"attach_id":1},{"session_id":OTHER,"attach_id":2}],"detached":[],"missing":[]}),
            )
            .await;
        };
        let client = async {
            let client = Client::connect(target, "test").await.unwrap();
            run(&client, wanted, ack, retry, out).await;
        };
        let reducer = async {
            assert_eq!(rx.recv().await, Some(Signal::Connected));
            let Some(Signal::Session { stamp, .. }) = rx.recv().await else {
                panic!("expected a snapshot");
            };
            ack_tx
                .send(Ack {
                    session: SID.into(),
                    stamp,
                    seq: Some(5),
                    resume: ResumeStatus::Ready,
                })
                .unwrap();
            tabs.send(vec![tab(SID, 1), tab(OTHER, 2)]).unwrap();
            change.send(()).unwrap();
            if let Some(message) = stop {
                assert!(matches!(rx.recv().await, Some(Signal::NotLive(_))));
                assert!(matches!(rx.recv().await, Some(Signal::NotLive(_))));
                assert_eq!(rx.recv().await, Some(Signal::Blocked(message)));
                quiet_done.await.unwrap();
                resync.send(1).unwrap();
            }
            assert_eq!(rx.recv().await, Some(Signal::Disconnected));
            assert_eq!(rx.recv().await, Some(Signal::Connected));
            rx
        };
        timeout(Duration::from_secs(8), async {
            tokio::pin!(client);
            let proof = async { let ((), _rx) = tokio::join!(mock, reducer); };
            tokio::select! { () = proof => {}, () = &mut client => panic!("the feed stopped too early") };
        }).await.unwrap();
    }

    mod attach_control_reconnect;
    mod recovery_wire;

    #[test]
    fn replacements_use_a_higher_id_without_a_detach() {
        let mut feed = Feed::new(1, 2);
        let mut held = Held::new();
        let first = feed.plan(&[tab(SID, 1), tab(OTHER, 2)], &mut held);
        assert_eq!(
            serde_json::to_value(first).unwrap(),
            json!({"attach":[{"session_id":SID,"attach_id":1},{"session_id":OTHER,"attach_id":2}],"detach":[]})
        );
        let same = feed.plan(&[tab(OTHER, 2), tab(SID, 1)], &mut held);
        assert!(same.attach.unwrap().is_empty());
        let replace = feed.plan(&[tab(OTHER, 2), tab(SID, 4)], &mut held);
        assert_eq!(
            serde_json::to_value(replace).unwrap(),
            json!({"attach":[{"session_id":SID,"attach_id":3}],"detach":[]})
        );
        let capped = [tab(SID, 4), tab("third", 5), tab(OTHER, 2)];
        let next = feed.plan(&capped, &mut held);
        assert_eq!(next.detach.unwrap(), [OTHER]);
        assert_eq!(next.attach.unwrap()[0].attach_id, 4);
        assert!(
            feed.frame(
                json!({"type":"session.detail","session_id":SID,"attach_id":1}),
                &mut held
            )
            .is_none()
        );
        assert!(
            feed.frame(
                json!({"type":"turn.started","session_id":SID,"seq":5}),
                &mut held
            )
            .is_none()
        );
        assert!(matches!(
            feed.frame(
                json!({"type":"session.deleted","session_id":SID}),
                &mut held
            ),
            Some(Signal::Session { .. })
        ));
        assert!(matches!(
            feed.frame(
                json!({"type":"session.status","scope":"fleet","session_id":SID,"seq":99}),
                &mut held
            ),
            Some(Signal::Fleet(_))
        ));
    }

    #[test]
    fn a_revoked_cursor_is_omitted_even_after_more_frames_are_applied() {
        let mut current = Feed::new(1, 1);
        let mut held = Held::new();
        let wanted = [tab(SID, 9)];
        current.plan(&wanted, &mut held);
        let Some(Signal::Session { stamp, .. }) = current.frame(
            json!({"type":"session.attached","attach_id":1,"session_id":SID,"epoch":"same","seq":5,"reset":true,"turn":null}),
            &mut held,
        ) else { panic!("expected a snapshot"); };
        let ack = |stamp, resume, seq| Ack {
            session: SID.into(),
            stamp,
            resume,
            seq,
        };
        current.acknowledge(ack(stamp, ResumeStatus::Ready, Some(5)), &mut held);
        current.acknowledge(
            ack(Stamp { stream: 0, ..stamp }, ResumeStatus::Blocked, None),
            &mut held,
        );
        let plan = Feed::new(2, 1).plan(&wanted, &mut held).attach.unwrap();
        assert_eq!(plan[0].after, Some(5));
        current.acknowledge(ack(stamp, ResumeStatus::Blocked, None), &mut held);
        current.frame(
            json!({"type":"turn.progress","session_id":SID,"seq":6}),
            &mut held,
        );
        current.acknowledge(ack(stamp, ResumeStatus::Unchanged, Some(6)), &mut held);
        let plan = Feed::new(2, 1).plan(&wanted, &mut held).attach.unwrap();
        assert_eq!(plan[0].after, None);
        assert_eq!(plan[0].epoch, None);
    }

    #[test]
    fn attach_fixtures_pass_the_wire_generation_and_sequence_guards() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/attach-stream.json"
        ))
        .unwrap();
        for case in fixture["attaches"].as_array().unwrap() {
            let mut feed = Feed::new(1, 1);
            feed.next_id = 6;
            let mut held = Held::new();
            let req = &case["request"];
            if let Some(after) = req["after"].as_u64() {
                held.insert(
                    (SID.into(), 9),
                    Resume {
                        epoch: req["epoch"].as_str().unwrap().into(),
                        seq: Some(after),
                        ready: true,
                        ..Resume::default()
                    },
                );
            }
            let control = feed.plan(&[tab(SID, 9)], &mut held);
            assert_eq!(
                serde_json::to_value(control.attach.unwrap().remove(0)).unwrap(),
                *req,
                "{}",
                case["name"]
            );
            let snapshot = case["attached"].clone();
            let seq = snapshot["seq"].as_u64().unwrap();
            let mut stale = snapshot.clone();
            stale["attach_id"] = json!(6);
            assert!(feed.frame(stale, &mut held).is_none());
            let Some(Signal::Session { stamp, frame, .. }) =
                feed.frame(snapshot.clone(), &mut held)
            else {
                panic!("{}", case["name"])
            };
            assert_eq!(frame, snapshot);
            assert!(feed.frame(snapshot.clone(), &mut held).is_none());
            assert!(
                feed.frame(
                    json!({"type":"turn.progress","session_id":SID,"seq":seq}),
                    &mut held
                )
                .is_none()
            );
            assert!(
                feed.frame(
                    json!({"type":"turn.progress","session_id":SID,"seq":seq + 1}),
                    &mut held
                )
                .is_some()
            );
            let mut next = Feed::new(2, 1);
            let wanted = [tab(SID, 9)];
            assert_eq!(
                next.plan(&wanted, &mut held).attach.unwrap()[0].after,
                if snapshot["reset"] == true {
                    None
                } else {
                    req["after"].as_u64()
                },
                "only previously applied state can be resumed"
            );
            feed.acknowledge(
                Ack {
                    session: SID.into(),
                    stamp,
                    seq: Some(seq),
                    resume: ResumeStatus::Ready,
                },
                &mut held,
            );
            let mut next = Feed::new(3, 1);
            let resumed = next.plan(&wanted, &mut held).attach.unwrap();
            assert_eq!(resumed[0].after, Some(seq));
            assert_eq!(resumed[0].epoch.as_deref(), snapshot["epoch"].as_str());
        }
    }
}
