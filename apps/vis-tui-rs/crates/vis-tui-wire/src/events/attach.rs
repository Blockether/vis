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
}

#[derive(Clone, Debug, PartialEq)]
pub enum Signal {
    Connected,
    Disconnected,
    Missing(Watch),
    Fleet(Value),
    Session { stamp: Stamp, frame: Value },
}

#[derive(Default)]
struct Resume {
    epoch: String,
    seq: Option<u64>,
    ready: bool,
}

enum Phase {
    Attaching,
    Attached { delivered: u64 },
    Missing,
}

struct Remote {
    stamp: Stamp,
    phase: Phase,
}

struct Feed {
    generation: u64,
    next_id: u64,
    limit: usize,
    remote: BTreeMap<String, Remote>,
    forms: Receipts,
    epoch: Option<String>,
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
        }
    }

    fn plan(&mut self, wanted: &[Watch], held: &mut Held) -> AttachRequest {
        held.retain(|(session, token), _| {
            wanted
                .iter()
                .any(|w| w.session == *session && w.token == *token)
        });
        let wanted = &wanted[..wanted.len().min(self.limit)];
        let mut detach = Vec::new();
        self.remote.retain(|sid, remote| {
            let keep = wanted.iter().any(|w| w.session == *sid);
            if !keep && !matches!(remote.phase, Phase::Missing) {
                detach.push(sid.clone());
            }
            keep
        });
        for sid in &detach {
            self.forms.forget(sid);
        }
        let mut attach = Vec::new();
        for w in wanted {
            if self
                .remote
                .get(&w.session)
                .is_some_and(|r| r.stamp.token == w.token)
            {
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
            self.remote.insert(
                w.session.clone(),
                Remote {
                    stamp,
                    phase: Phase::Attaching,
                },
            );
        }
        AttachRequest {
            attach: Some(attach),
            detach: Some(detach),
        }
    }

    fn acknowledge(&self, ack: Ack, held: &mut Held) {
        let Some(remote) = self
            .remote
            .get(&ack.session)
            .filter(|r| r.stamp == ack.stamp)
        else {
            return;
        };
        let Phase::Attached { delivered } = remote.phase else {
            return;
        };
        let Some(resume) = held.get_mut(&(ack.session, ack.stamp.token)) else {
            return;
        };
        if ack.seq.is_some_and(|seq| seq <= delivered) {
            resume.seq = resume.seq.max(ack.seq);
        }
        match ack.resume {
            ResumeStatus::Unchanged => {}
            ResumeStatus::Ready => resume.ready = true,
            ResumeStatus::Blocked => resume.ready = false,
        }
    }

    fn missing(&mut self, reply: AttachResponse) -> Vec<Watch> {
        reply
            .missing
            .into_iter()
            .filter_map(|sid| {
                let remote = self.remote.get_mut(&sid)?;
                remote.phase = Phase::Missing;
                Some(Watch {
                    session: sid,
                    token: remote.stamp.token,
                })
            })
            .collect()
    }

    fn frame(&mut self, mut frame: Value, held: &mut Held) -> Option<Signal> {
        if frame["scope"] == "fleet" {
            return Some(Signal::Fleet(frame));
        }
        let sid = frame["session_id"].as_str()?;
        let remote = self.remote.get_mut(sid)?;
        let matches = frame["attach_id"].as_u64() == Some(remote.stamp.attach);
        match frame["type"].as_str()? {
            "session.deleted" => {}
            "session.attached" if matches && matches!(remote.phase, Phase::Attaching) => {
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
                self.forms.forget(sid);
                held.insert(
                    (sid.to_owned(), remote.stamp.token),
                    Resume {
                        epoch,
                        seq: None,
                        ready: !reset,
                    },
                );
                remote.phase = Phase::Attached { delivered };
                if let Some(frames) = frame["turn"]
                    .get_mut("frames")
                    .and_then(Value::as_array_mut)
                {
                    for seed in frames {
                        self.forms.decode(seed);
                    }
                }
            }
            "session.detail" if matches && matches!(remote.phase, Phase::Attached { .. }) => {}
            "session.attached" | "session.detail" => return None,
            _ => {
                let Phase::Attached { delivered } = &mut remote.phase else {
                    return None;
                };
                let seq = frame["seq"].as_u64()?;
                if seq <= *delivered {
                    return None;
                }
                *delivered = seq;
                self.forms.decode(&mut frame);
            }
        }
        Some(Signal::Session {
            stamp: remote.stamp,
            frame,
        })
    }
}

/// Run one fleet and session stream. Tab changes send controls, not new GETs.
pub async fn run(
    client: &Client,
    mut wanted: watch::Receiver<Vec<Watch>>,
    mut ack: mpsc::UnboundedReceiver<Ack>,
    out: mpsc::Sender<Signal>,
) {
    let mut held = Held::new();
    let mut feed = Feed::new(0, ATTACH_MAX_SESSIONS);
    let mut generation = 0;
    let mut attempt = 0;
    loop {
        generation += 1;
        let started = Instant::now();
        tokio::select! {
            () = out.closed() => return,
            _ = one_feed(client, generation, &mut feed, &mut wanted, &mut ack, &mut held, &out) => {},
        }
        if out.send(Signal::Disconnected).await.is_err() {
            return;
        }
        if started.elapsed() > Duration::from_secs(5) {
            attempt = 0;
        }
        let delay = sleep(Duration::from_millis((attempt + 1) * 250));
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
        attempt = (attempt + 1).min(19);
    }
}

async fn one_feed(
    client: &Client,
    generation: u64,
    feed: &mut Feed,
    wanted: &mut watch::Receiver<Vec<Watch>>,
    ack: &mut mpsc::UnboundedReceiver<Ack>,
    held: &mut Held,
    out: &mpsc::Sender<Signal>,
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
    // The reducer may finish a read while the next stream is opening. Apply
    // those acknowledgments to the old generation before it loses its stamps.
    while let Ok(applied) = ack.try_recv() {
        feed.acknowledge(applied, held);
    }
    *feed = Feed::new(generation, limit);
    feed.epoch = Some(ready.epoch);
    let mut changed = true;
    let mut pending = None;
    let result = loop {
        if changed && pending.is_none() {
            let plan = feed.plan(&wanted.borrow_and_update(), held);
            changed = false;
            if plan.attach.as_ref().is_some_and(|v| !v.is_empty())
                || plan.detach.as_ref().is_some_and(|v| !v.is_empty())
            {
                pending = Some(Box::pin(control(client, &ready.stream_id, plan)));
            }
        }
        tokio::select! {
            applied = ack.recv() => match applied {
                Some(applied) => feed.acknowledge(applied, held),
                None => break Ok(()),
            },
            update = wanted.changed() => {
                if update.is_err() { break Ok(()); }
                changed = true;
            },
            reply = async { pending.as_mut().unwrap().await }, if pending.is_some() => {
                pending = None;
                match reply {
                    Ok(reply) => {
                        for missing in feed.missing(reply) {
                            if out.send(Signal::Missing(missing)).await.is_err() { break; }
                        }
                    },
                    Err(err) => break Err(err),
                }
            },
            frame = reader.next() => {
                let frame = match frame { Ok(frame) => frame, Err(err) => break Err(err) };
                if let Some(signal) = feed.frame(frame, held)
                    && out.send(signal).await.is_err()
                {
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
) -> Result<AttachResponse, Error> {
    let body = serde_json::to_vec(&plan).map_err(|_| Error::Decode)?;
    if body.len() > ATTACH_CONTROL_MAX_BYTES {
        return Err(Error::Unavailable);
    }
    let req = client
        .request(
            Method::POST,
            &format!("/v1/attach/{}", crate::client::encoded(stream_id)),
        )
        .header("Content-Type", "application/json")
        .timeout(OPEN_WAIT)
        .body(body);
    let response = client.raw(req).await?;
    // Any refused control (including 404, 409 and 413) invalidates the plan.
    // Do not surface the URL or body of this request.
    if response.status() != StatusCode::OK {
        return Err(Error::Unavailable);
    }
    response.json().await.map_err(|_| Error::Decode)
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
        }
    }

    #[tokio::test]
    async fn refused_control_reopens_one_stream_with_the_last_applied_sequence() {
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
            reply(control, "413 Payload Too Large", json!({})).await;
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
            run(&client, wanted, ack, out).await;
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
        let fixture: Value = serde_json::from_str(include_str!("../../../../../../packages/vis-contract/resources/vis-contract/fixtures/attach-stream.json")).unwrap();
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
            let Some(Signal::Session { stamp, frame }) = feed.frame(snapshot.clone(), &mut held)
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
                None,
                "no applied state yet"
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
