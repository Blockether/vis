//! Many sessions at once on the runtime of the gateway, with its real worker threads.

use super::*;
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::future::poll_fn;
use vis_gateway_core::Header;
use vis_llm_providers::canonical::StreamEvent;

const SESSIONS: usize = 24;
/// Clients that ask all read routes while the turns run.
const CLIENTS: usize = 4;
const LIMIT: Duration = Duration::from_secs(60);

/// The answer to a request: its own words in small parts, so a mixed-up answer shows.
fn parts(request: &str) -> Vec<String> {
    (0..12).map(|n| format!("{request} part {n}. ")).collect()
}

/// The request of this call. A request is one word that starts with `ask-`.
fn asked(call: &CallRequest) -> String {
    let text = vis_codec::json::to_string(&call.request.messages).unwrap();
    let start = text.rfind("ask-").expect("a scripted request");
    text[start..]
        .chars()
        .take_while(|c| c.is_ascii_alphanumeric() || *c == '-')
        .collect()
}

/// Answers each request in parts. A request with `hold` in it never ends by itself.
struct Talker;
impl Provider for Talker {
    fn request(
        &self,
        call: CallRequest,
    ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        let request = asked(&call);
        Box::pin(async move {
            Ok(Box::pin(Talk {
                parts: parts(&request).into(),
                hold: request.contains("hold"),
                text: String::new(),
                wait: None,
                ended: false,
            }) as Pin<Box<dyn ProviderStream>>)
        })
    }
}

struct Talk {
    parts: VecDeque<String>,
    hold: bool,
    text: String,
    wait: Option<BoxFuture<'static, ()>>,
    ended: bool,
}
impl ProviderStream for Talk {
    fn poll_frame(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        if let Some(wait) = &mut self.wait {
            std::task::ready!(wait.as_mut().poll(cx));
            self.wait = None;
        }
        if let Some(text) = self.parts.pop_front() {
            self.text.push_str(&text);
            // Some parts come at once and some after a wait.
            let ms = u64::try_from((self.text.len() * 7) % 3).unwrap();
            self.wait = (ms != 0).then(|| {
                Box::pin(tokio::time::sleep(Duration::from_millis(ms))) as BoxFuture<'static, ()>
            });
            return Poll::Ready(Some(ProviderFrame::Event(StreamEvent::TextDelta {
                index: 0,
                text,
            })));
        }
        if self.hold {
            return Poll::Pending;
        }
        if std::mem::replace(&mut self.ended, true) {
            return Poll::Ready(None);
        }
        let reply = FinalResponse {
            parts: vec![
                Content::Text {
                    text: self.text.clone(),
                }
                .into(),
            ]
            .into(),
            finish: Some(canonical::FinishReason::Stop),
            ..Default::default()
        };
        Poll::Ready(Some(ProviderFrame::Reply(Box::new(reply))))
    }
}

struct Talkers(Scripted);
impl Factories for Talkers {
    fn build<'a>(
        &'a self,
        facts: &'a SessionFacts,
        turn: &'a Turn,
        warmer: CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        Box::pin(async move {
            let mut execution = self.0.build(facts, turn, warmer).await?;
            execution.provider = Arc::new(Talker);
            Ok(execution)
        })
    }
}

/// What a reader of one session got, over all its connections.
#[derive(Default)]
struct Seen {
    events: Lock<Vec<Value>>,
    /// The last `seq` of the reader.
    cursor: AtomicU64,
    /// The number of connections.
    opened: AtomicU64,
}

impl Seen {
    fn turns(&self, kinds: &[&str]) -> Vec<String> {
        self.events
            .lock()
            .iter()
            .filter(|event| kinds.contains(&event["type"].as_str().unwrap()))
            .map(|event| event["turn_id"].as_str().unwrap().to_owned())
            .collect()
    }

    fn ends(&self) -> Vec<String> {
        self.turns(&[
            "turn.completed",
            "turn.cancelled",
            "turn.failed",
            "turn.interrupted",
        ])
    }

    fn deleted(&self) -> Vec<String> {
        self.turns(&["turn.queued.deleted"])
    }

    fn has_text(&self, turn: &str) -> bool {
        self.events
            .lock()
            .iter()
            .any(|event| event["type"] == "step.text" && event["turn_id"] == turn)
    }
}

/// Read one connection of a session until `events` events came, or until the task is
/// dropped. Replay can coalesce updates; live events must be consecutive.
async fn read(h: &Harness, sid: &str, seen: &Seen, events: usize) {
    let after = seen.cursor.load(Ordering::SeqCst);
    let mut request = Request::new("GET", &format!("/v1/events?sids={sid}:{after}"));
    request
        .headers
        .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
    let Body::Stream(mut stream) = h.gateway.handle(request).await.body else {
        panic!("expected an event stream")
    };
    // The ready cursor is the replay start. Sample the head after subscribing,
    // before notifying producers, as an upper bound on the replay window.
    let through = h.gateway.events().head(sid).unwrap_or(after);
    seen.opened.fetch_add(1, Ordering::SeqCst);
    let mut decoder = vis_codec::sse::Decoder::default();
    let mut ready = false;
    let mut count = 0;
    while let Some(bytes) = poll_fn(|cx| stream.as_mut().poll_next(cx)).await {
        for item in decoder.push(&bytes).unwrap() {
            let vis_codec::sse::Item::Event(event) = item else {
                continue;
            };
            let event: Value = serde_json::from_str(&event.data).unwrap();
            if event["type"] == "subscription.ready" {
                assert!(!ready);
                assert_eq!(event["cursor"].as_u64(), Some(after));
                ready = true;
                continue;
            }
            let last = seen.cursor.load(Ordering::SeqCst);
            let seq = event["seq"].as_u64().unwrap();
            assert!(seq > last, "{sid}: {seq} came after {last}: {event}");
            assert!(ready, "{sid}: event before subscription.ready");
            if seq > through {
                assert_eq!(
                    seq,
                    last.max(through) + 1,
                    "{sid}: an event is lost before {event}"
                );
            }
            seen.events.lock().push(event);
            seen.cursor.store(seq, Ordering::SeqCst);
            count += 1;
        }
        if count >= events {
            return;
        }
    }
}

/// Keep reading, with a new connection after each `events` events. The first one is open.
async fn follow(h: &Arc<Harness>, sid: &str, seen: &Arc<Seen>, events: usize) -> Reader {
    let before = seen.opened.load(Ordering::SeqCst);
    let reader = Reader(tokio::spawn({
        let (h, sid, seen) = (h.clone(), sid.to_owned(), seen.clone());
        async move {
            loop {
                read(&h, &sid, &seen, events).await;
            }
        }
    }));
    wait("connection", || seen.opened.load(Ordering::SeqCst) > before).await;
    reader
}

struct Reader(tokio::task::JoinHandle<()>);
impl Reader {
    /// Stop the reader. A failed check of the reader fails the test.
    async fn stop(self) {
        self.0.abort();
        if let Err(error) = self.0.await
            && let Ok(panic) = error.try_into_panic()
        {
            std::panic::resume_unwind(panic);
        }
    }
}

/// Send one GET request. The JSON of the answer, or null for another body.
async fn get(h: &Harness, path: &str) -> Value {
    let mut request = Request::new("GET", path);
    request
        .headers
        .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
    let answer = h.gateway.handle(request).await;
    // 501 and 503 name a service that the harness does not have.
    let known = answer.status < 500 || matches!(answer.status, 501 | 503);
    assert!(known, "GET {path}: {}", answer.status);
    match answer.body {
        Body::Bytes(bytes) => serde_json::from_slice(&bytes).unwrap_or_default(),
        _ => Value::Null,
    }
}

/// Ask every read route of the contract again and again, each time for another session.
/// `rounds` counts the finished passes over the routes.
async fn browse(h: &Harness, client: usize, rounds: &AtomicU64) {
    for turn in client.. {
        let list = get(h, "/v1/sessions?limit=200").await;
        let rows = list["sessions"].as_array().unwrap();
        let ids: BTreeSet<_> = rows.iter().map(|row| row["id"].as_str().unwrap()).collect();
        assert_eq!(ids.len(), rows.len(), "a session is twice in the list");
        let Some(sid) = ids.iter().nth(turn % ids.len().max(1)) else {
            tokio::task::yield_now().await;
            continue;
        };
        let page = get(h, &format!("/v1/sessions/{sid}/transcript")).await;
        let tid = page["turns"][0]["turn_id"].as_str().unwrap_or("none");
        for route in vis_contract::routes::ROUTES {
            if route.method != vis_contract::routes::Method::Get {
                continue;
            }
            let path: Vec<_> = route
                .path
                .split('/')
                .map(|part| match part {
                    ":sid" => sid,
                    ":tid" => tid,
                    _ if part.starts_with([':', '*']) => "none",
                    _ => part,
                })
                .collect();
            get(h, &path.join("/")).await;
        }
        rounds.fetch_add(1, Ordering::SeqCst);
    }
}

async fn wait(what: &str, check: impl Fn() -> bool) {
    let end = tokio::time::Instant::now() + LIMIT;
    while !check() {
        assert!(tokio::time::Instant::now() < end, "no {what} in time");
        tokio::time::sleep(Duration::from_millis(2)).await;
    }
}

async fn ask(h: &Harness, sid: &str, request: &str) -> String {
    let turn = h.submit(sid, json!({"request": request})).await;
    turn["turn_id"].as_str().unwrap().to_owned()
}

/// The text of each turn, built from the events as a client does it. Each turn has one
/// step. The last form of a step leaves out the text that becomes the answer.
fn streamed(events: &[Value]) -> HashMap<&str, String> {
    let mut turns: HashMap<&str, (u64, String)> = HashMap::new();
    for event in events {
        let turn = event["turn_id"].as_str().unwrap_or_default();
        if event["type"] == "step.updated" {
            let step = &event["step"];
            let held = turns.entry(turn).or_default();
            let revision = step["revision"].as_u64().unwrap();
            assert!(revision > held.0, "an old step came late: {event}");
            held.0 = revision;
            if let Some(text) = step["assistant_prose"].as_str() {
                assert!(text.starts_with(&held.1), "the text changed: {event}");
                held.1 = text.to_owned();
            }
        } else if event["type"] == "step.text" {
            let held = turns.get_mut(turn).unwrap();
            assert_eq!(event["base_revision"], held.0, "lost text: {event}");
            held.0 = event["revision"].as_u64().unwrap();
            assert_eq!(event["offset"], held.1.len(), "a hole in the text: {event}");
            held.1.push_str(event["text"].as_str().unwrap());
        }
    }
    let text = turns.into_iter().map(|(turn, (_, text))| (turn, text));
    text.collect()
}

/// The life of one session: three rounds beside all other sessions, then a turn that the
/// drain stops.
struct Life {
    sid: String,
    steady: Arc<Seen>,
    reopened: Arc<Seen>,
    /// The request of each admitted turn.
    asked: BTreeMap<String, String>,
    cancelled: BTreeSet<String>,
}

impl Life {
    async fn new(h: &Harness, n: usize) -> Self {
        Self {
            sid: h.session(Some(&format!("Session {n}"))).await,
            steady: Arc::default(),
            reopened: Arc::default(),
            asked: BTreeMap::new(),
            cancelled: BTreeSet::new(),
        }
    }

    async fn path(&self, h: &Harness, method: &str, path: &str) -> (u16, Value) {
        h.call(
            method,
            &format!("/v1/sessions/{}/{path}", self.sid),
            Value::Null,
        )
        .await
    }

    async fn ask(&mut self, h: &Harness, request: String) -> String {
        let id = ask(h, &self.sid, &request).await;
        self.asked.insert(id.clone(), request);
        id
    }

    /// Each reader saw each turn end or leave the queue.
    async fn settle(&self, h: &Harness) {
        wait("end of all turns", || {
            [&self.steady, &self.reopened].into_iter().all(|seen| {
                let mut done = seen.ends();
                done.extend(seen.deleted());
                self.asked.keys().all(|id| done.contains(id))
            })
        })
        .await;
        wait("free session", || {
            !h.turns.0.runs.lock().active.contains_key(&self.sid)
        })
        .await;
    }

    async fn round(&mut self, h: &Arc<Harness>, n: usize, round: usize) {
        let steady = follow(h, &self.sid, &self.steady, usize::MAX).await;
        let reopened = follow(h, &self.sid, &self.reopened, 3 + n % 5).await;
        let name = |part: &str| format!("ask-{n}-{round}-{part}");
        match round {
            // One turn runs and two wait, admitted at the same time.
            0 => {
                let (a, b, c) = (name("a"), name("b"), name("c"));
                let ids = tokio::join!(
                    ask(h, &self.sid, &a),
                    ask(h, &self.sid, &b),
                    ask(h, &self.sid, &c)
                );
                self.asked.extend([(ids.0, a), (ids.1, b), (ids.2, c)]);
            }
            // Cancel the running turn twice at once and ask again. A stop deletes what
            // waited before it, and a later request runs.
            1 => {
                let held = self.ask(h, name("hold")).await;
                let waited = self.ask(h, name("waited")).await;
                wait("text of the held turn", || self.steady.has_text(&held)).await;
                let path = format!("turns/{held}/cancel");
                let after = name("after");
                let answers = tokio::join!(
                    self.path(h, "POST", &path),
                    self.path(h, "POST", &path),
                    ask(h, &self.sid, &after)
                );
                for (code, answer) in [answers.0, answers.1] {
                    assert!(matches!(code, 200 | 202), "{code} {answer}");
                }
                self.asked.insert(answers.2, after);
                wait("end of the held turn", || {
                    self.steady.ends().contains(&held)
                })
                .await;
                self.cancelled.insert(held);
                wait("end of the queued turn", || {
                    self.steady.deleted().contains(&waited)
                })
                .await;
            }
            // Delete a queued turn while the turn before it ends.
            _ => {
                self.ask(h, name("a")).await;
                let queued = self.ask(h, name("b")).await;
                tokio::time::sleep(Duration::from_millis(u64::try_from(n % 24).unwrap())).await;
                let (code, answer) = self.path(h, "DELETE", &format!("turns/{queued}")).await;
                self.settle(h).await;
                assert_eq!(self.steady.deleted().contains(&queued), code == 200);
                assert!(matches!(code, 200 | 409), "{code} {answer}");
            }
        }
        self.settle(h).await;
        steady.stop().await;
        reopened.stop().await;
    }

    /// Compare what both readers got with the stored session.
    async fn check(&self, h: &Harness, parked: &BTreeSet<String>, queued: &BTreeSet<String>) {
        let sid = &self.sid;
        let (code, page) = self.path(h, "GET", "transcript").await;
        assert_eq!(code, 200, "{page}");
        let count = |list: &[String], id: &String| list.iter().filter(|other| *other == id).count();
        let deleted = self.steady.deleted();
        assert_eq!(deleted, self.reopened.deleted(), "{sid}");
        for seen in [&self.steady, &self.reopened] {
            let (starts, ends) = (seen.turns(&["turn.started"]), seen.ends());
            for id in self.asked.keys() {
                let start = 1 - count(&deleted, id) - usize::from(queued.contains(id));
                let end = start - usize::from(parked.contains(id));
                assert_eq!(count(&starts, id), start, "{sid}: starts of {id}");
                assert_eq!(count(&ends, id), end, "{sid}: ends of {id}");
            }
            assert_eq!(
                starts.len(),
                self.asked.len() - deleted.len() - queued.len(),
                "{sid}: only the asked turns run"
            );
        }
        let started = self.steady.turns(&["turn.started"]);
        let events = self.steady.events.lock();
        let streamed = streamed(&events);
        let ends: HashMap<_, _> = events
            .iter()
            .filter(|event| event["content"].is_array())
            .map(|event| (event["turn_id"].as_str().unwrap(), &event["content"]))
            .collect();
        let rows = page["turns"].as_array().unwrap();
        let ids: Vec<_> = rows.iter().map(|row| row["turn_id"].clone()).collect();
        assert_eq!(json!(ids), json!(started), "{sid}: the order of the turns");
        for row in rows {
            let id = row["turn_id"].as_str().unwrap();
            let request = &self.asked[id];
            assert_eq!(row["request"], json!(request), "{sid}");
            let whole = parts(request).concat();
            let shown = &streamed[id];
            if parked.contains(id) {
                assert_eq!(
                    row["steps"][0]["assistant_prose"],
                    json!(shown),
                    "{sid}: {id}"
                );
                assert!(whole.starts_with(shown), "{sid}: {id} has its own text");
                continue;
            }
            let stored = row["content"][0]["markdown"].as_str().unwrap();
            assert_eq!(ends[id][0]["markdown"], stored, "{sid}: the end of {id}");
            assert_eq!(shown.trim_end(), stored, "{sid}: the text of {id}");
            if self.cancelled.contains(id) {
                assert_eq!(row["status"], "cancelled", "{sid}: {id}");
                assert!(whole.starts_with(stored), "{sid}: {id} has its own text");
            } else {
                assert_eq!(row["status"], "done", "{sid}: {id}");
                assert_eq!(stored, whole.trim_end(), "{sid}: {id} has its whole text");
            }
        }
    }
}
async fn harness(home: &Home) -> Arc<Harness> {
    let factories = Talkers(Scripted {
        script: Arc::default(),
        titles: false,
    });
    Arc::new(
        Harness::start_with(home, factories, "{}", |_| {
            (Arc::new(TestRouting), Services::default().providers)
        })
        .await,
    )
}

#[test]
fn replay_coalesces_progress_but_live_updates_are_consecutive() {
    crate::gateway_runtime().unwrap().block_on(async {
        let home = Home::on_disk();
        let h = harness(&home).await;
        let sid = h.session(None).await;
        let seen = Arc::new(Seen::default());
        let hub = h.gateway.services().events.hub();
        let progress = |text: &str| {
            let update = vis_contract::event::TurnProgress::new("turn".into(), text.into());
            hub.publish(
                &sid,
                1,
                vis_events::Payload::TurnProgress(update.into()),
                false,
            )
            .unwrap()
            .seq()
        };
        seen.cursor.store(progress("first") - 1, Ordering::SeqCst);
        let retained = progress("second");
        let publish = async {
            wait("replayed progress", || {
                seen.cursor.load(Ordering::SeqCst) == retained
            })
            .await;
            [retained, progress("third"), progress("fourth")]
        };
        let (_, expected) = tokio::time::timeout(LIMIT, async {
            tokio::join!(read(&h, &sid, &seen, 3), publish)
        })
        .await
        .unwrap();
        let sequences: Vec<_> = seen
            .events
            .lock()
            .iter()
            .map(|event| event["seq"].as_u64().unwrap())
            .collect();
        assert_eq!(sequences, expected);
        Arc::into_inner(h).unwrap().stop().await;
    });
}

#[test]
fn many_sessions_run_at_once_and_lose_nothing() {
    crate::gateway_runtime().unwrap().block_on(async {
        let home = Home::on_disk();
        let h = harness(&home).await;
        // Time goes on, and the retention releases each session that nobody uses.
        let ticks = tokio::spawn({
            let h = h.clone();
            async move {
                loop {
                    tokio::time::sleep(Duration::from_millis(1)).await;
                    h.clock.0.fetch_add(1, Ordering::SeqCst);
                    h.turns.sweep_sessions(1);
                }
            }
        });
        let rounds = Arc::new(AtomicU64::new(0));
        let clients: Vec<_> = (0..CLIENTS)
            .map(|client| {
                let (h, rounds) = (h.clone(), rounds.clone());
                Reader(tokio::spawn(async move {
                    browse(&h, client, &rounds).await;
                }))
            })
            .collect();
        let mut lives = tokio::task::JoinSet::new();
        for n in 0..SESSIONS {
            let h = h.clone();
            lives.spawn(async move {
                let mut life = Life::new(&h, n).await;
                for round in 0..3 {
                    life.round(&h, n, round).await;
                }
                life
            });
        }
        let mut done = lives.join_all().await;

        // Stop the gateway while each session streams a turn and gets another one.
        let mut readers = Vec::new();
        for (n, life) in done.iter_mut().enumerate() {
            readers.push(follow(&h, &life.sid, &life.steady, usize::MAX).await);
            readers.push(follow(&h, &life.sid, &life.reopened, 4).await);
            let held = life.ask(&h, format!("ask-{n}-hold-drain")).await;
            wait("text before the drain", || life.steady.has_text(&held)).await;
        }
        let late = async {
            for (n, life) in done.iter_mut().enumerate() {
                life.ask(&h, format!("ask-{n}-late")).await;
            }
        };
        let (drain, ()) = tokio::join!(h.turns.drain_turns(0, 30_000), late);
        let drain = drain.unwrap();
        assert_eq!((drain.running, drain.parked), (0, SESSIONS));
        for life in &done {
            let head = || h.gateway.events().head(&life.sid).unwrap();
            wait("last event", || {
                life.steady.cursor.load(Ordering::SeqCst) == head()
            })
            .await;
            wait("start of the last turn", || {
                life.reopened.turns(&["turn.started"]).len()
                    == life.steady.turns(&["turn.started"]).len()
            })
            .await;
        }
        for reader in readers.into_iter().chain(clients) {
            reader.stop().await;
        }
        assert!(
            rounds.load(Ordering::SeqCst) > 0,
            "no client asked all routes"
        );
        for life in &done {
            let of = |part: &str| -> BTreeSet<String> {
                let asked = life.asked.iter();
                asked
                    .filter(|(_, request)| request.ends_with(part))
                    .map(|(id, _)| id.clone())
                    .collect()
            };
            life.check(&h, &of("hold-drain"), &of("late")).await;
        }
        ticks.abort();
        drop(ticks.await);
        let h = Arc::into_inner(h).expect("no task holds the gateway");
        h.stop().await;
    });
}
