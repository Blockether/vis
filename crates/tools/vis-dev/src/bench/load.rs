//! What a person waits for while many sessions run. See `docs/LOAD-BENCH.md`.

mod machine;
mod model;
mod results;

use std::collections::BTreeMap;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::Mutex;
use std::thread;
use std::time::{Duration, Instant};

use serde_json::{Value, json};

use super::gateway::{self, Gateway, Setup};
use super::http::{Client, Events, at};
use super::{Options, build_id, create_session, say, session_events, temp_home};
use machine::Reading;
use model::{Counts, Model, Plan, Requests, micros, stamps};
use results::Metrics;

/// Change it when the workload changes, so that old results are not compared.
const VERSION: u64 = 1;
const REPEATS: usize = 5;
/// Sessions start their turns in this time, before the measurement.
const WARM_UP: Duration = Duration::from_millis(400);
/// The sessions start their first turn at a random time in this part of the warm-up.
const SPREAD_US: usize = 300_000;
/// A repeat is invalid when other programs use more than this share of the cores.
const FOREIGN_SHARE: f64 = 0.25;
/// Wait this long for other programs to end their work before a cell.
const QUIET_WAIT: Duration = Duration::from_secs(10);
/// Try a cell this often in a repeat until other work does not disturb it.
const TRIES: usize = 2;
/// Give a cell up after this many runs.
const MOST_RUNS: usize = 12;
const PROBE_GAP: Duration = Duration::from_millis(5);
const LIST_GAP: Duration = Duration::from_millis(100);
const SESSIONS: usize = 40;
/// Sessions with a long history, for the heavy role and for the opens.
const LONG: usize = 5;

const STREAM: Plan = Plan {
    steps: 1,
    pieces: 50,
    gap_us: 12_000,
    first_us: 100_000,
    output: 0,
};
const TOOLS: Plan = Plan {
    steps: 3,
    pieces: 12,
    gap_us: 12_000,
    first_us: 60_000,
    output: 8_000,
};
/// A session that streams and prints as fast as a real one can.
const HEAVY: Plan = Plan {
    steps: 4,
    pieces: 150,
    gap_us: 1_000,
    first_us: 20_000,
    output: 60_000,
};

/// The cells of a run.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) enum Scale {
    #[default]
    Short,
    /// All scenes and sizes, with a longer window.
    Long,
    /// The mixed scene beside busy processes.
    Busy,
}

impl Scale {
    fn window(self) -> Duration {
        Duration::from_millis(if self == Self::Long { 5_000 } else { 1_000 })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Scene {
    Stream,
    Tools,
    /// No turns. Three clients open long sessions, this many each second.
    Open,
    /// One heavy session beside sessions that only stream.
    Heavy,
    Mixed,
    /// The mixed scene while two busy processes for each core run.
    Busy,
    /// The same, but the busy processes have the priority of agent commands.
    BusyNice,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Cell {
    scene: Scene,
    sessions: usize,
}

impl Cell {
    fn name(self) -> String {
        let scene = match self.scene {
            Scene::Stream => "stream",
            Scene::Tools => "tools",
            Scene::Open => "open",
            Scene::Heavy => "heavy",
            Scene::Mixed => "mixed",
            Scene::Busy => "busy",
            Scene::BusyNice => "busy-nice",
        };
        format!("{scene}.{:02}", self.sessions)
    }

    fn plan(self, index: usize) -> Option<Plan> {
        match self.scene {
            Scene::Stream => Some(STREAM),
            Scene::Tools => Some(TOOLS),
            Scene::Open => None,
            Scene::Heavy => Some(if index == 0 { HEAVY } else { STREAM }),
            Scene::Mixed | Scene::Busy | Scene::BusyNice => Some(match index % 8 {
                7 => HEAVY,
                1 | 3 | 5 => TOOLS,
                _ => STREAM,
            }),
        }
    }

    /// The clients that open long sessions, and the opens of all of them in a second.
    fn opens(self) -> (u32, u32) {
        match self.scene {
            Scene::Open => {
                let opens = u32::try_from(self.sessions).unwrap_or(1);
                (opens.min(3), opens)
            }
            Scene::Mixed | Scene::Busy | Scene::BusyNice => (1, 2),
            Scene::Stream | Scene::Tools | Scene::Heavy => (0, 1),
        }
    }
}

fn cells(scale: Scale) -> Vec<Cell> {
    let mut cells = Vec::new();
    let mut add = |scene, sizes: &[usize]| {
        cells.extend(sizes.iter().map(|&sessions| Cell { scene, sessions }));
    };
    match scale {
        Scale::Busy => {
            for scene in [Scene::Mixed, Scene::Busy, Scene::BusyNice] {
                add(scene, &[20]);
            }
        }
        Scale::Long => {
            for scene in [Scene::Stream, Scene::Tools, Scene::Open, Scene::Mixed] {
                add(scene, &[1, 5, 20, 40]);
            }
            add(Scene::Heavy, &[5, 20, 40]);
        }
        Scale::Short => {
            add(Scene::Mixed, &[1, 5, 20, 40]);
            for scene in [Scene::Stream, Scene::Tools, Scene::Open, Scene::Heavy] {
                add(scene, &[20]);
            }
        }
    }
    cells
}

/// Small repeatable random numbers (xorshift).
#[derive(Debug)]
struct Random(u64);

impl Random {
    fn below(&mut self, limit: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        let limit = u64::try_from(limit.max(1)).unwrap_or(1);
        usize::try_from(self.0.checked_rem(limit).unwrap_or(0)).unwrap_or(0)
    }

    fn shuffle<T>(&mut self, items: &mut [T]) {
        for end in (1..items.len()).rev() {
            items.swap(end, self.below(end.saturating_add(1)));
        }
    }
}

/// Processes that only use the CPU. Drop stops them.
#[derive(Debug)]
struct Busy(Vec<Child>);

impl Busy {
    fn start(scene: Scene) -> io::Result<Self> {
        let nice = match scene {
            Scene::Busy => "0",
            Scene::BusyNice => "10",
            Scene::Stream | Scene::Tools | Scene::Open | Scene::Heavy | Scene::Mixed => {
                return Ok(Self(Vec::new()));
            }
        };
        let mut busy = Self(Vec::new());
        for _ in 0..cores().saturating_mul(2) {
            let child = Command::new("nice")
                .args(["-n", nice, "/bin/sh", "-c", "while :; do :; done"])
                .stdin(Stdio::null())
                .spawn()?;
            busy.0.push(child);
        }
        Ok(busy)
    }
}

impl Drop for Busy {
    fn drop(&mut self) {
        for child in &mut self.0 {
            child
                .kill()
                .and_then(|()| child.wait())
                .map(drop)
                .unwrap_or_default();
        }
    }
}

fn cores() -> usize {
    thread::available_parallelism().map_or(1, usize::from)
}

#[derive(Debug)]
struct Session {
    id: String,
    client: Client,
    events: Events,
}

/// The measured part of a cell.
#[derive(Clone, Copy, Debug)]
struct Window {
    start: Instant,
    end: Instant,
}

/// Samples in ms.
#[derive(Debug, Default)]
struct Samples {
    probe: Vec<f64>,
    list: Vec<f64>,
    open: Vec<f64>,
    text: Vec<f64>,
    turn: Vec<f64>,
    /// The parts of a turn that the gateway takes, for each kind of turn.
    parts: BTreeMap<String, Vec<f64>>,
}

/// The times of one turn in ms.
#[derive(Debug, Default)]
struct Turn {
    texts: Vec<(u64, f64)>,
    /// All time that the model did not take.
    extra: f64,
    /// From the request of the client to the first request to the model.
    start: f64,
    /// From the end of each reply with a tool call to the next request.
    steps: Vec<f64>,
    /// From the end of the last reply to the end of the turn.
    end: f64,
}

impl Turn {
    fn new(texts: Texts, begin: Instant, requests: &Requests, end: Instant) -> Self {
        let between = |from: Instant, to: Instant| ms(to.saturating_duration_since(from));
        let first = requests.first().map_or(end, |(at, _)| *at);
        let last = requests.last().map_or(end, |(_, done)| *done);
        let mut turn = Self {
            texts: texts.late,
            start: between(begin, first),
            steps: requests
                .windows(2)
                .filter_map(|pair| match pair {
                    [(_, done), (next, _)] => Some(between(*done, *next)),
                    _ => None,
                })
                .collect(),
            end: between(last, end),
            ..Self::default()
        };
        turn.extra = turn.start + turn.steps.iter().sum::<f64>() + turn.end;
        turn
    }
}

/// What the gateway did in one window.
#[derive(Debug)]
struct Seen {
    used: machine::Use,
    log: String,
    model: Counts,
}

/// The delay of each text piece of a turn, with the time that the model sent it.
#[derive(Debug, Default)]
struct Texts {
    last: u64,
    late: Vec<(u64, f64)>,
}

impl Texts {
    /// An event can repeat the text of the event before it.
    fn add(&mut self, text: &str, now: u64) {
        for stamp in stamps(text) {
            if stamp > self.last {
                self.last = stamp;
                let late = Duration::from_micros(now.saturating_sub(stamp));
                self.late.push((stamp, ms(late)));
            }
        }
    }
}

/// The turns of one session in a cell.
#[derive(Debug)]
struct Task<'a> {
    session: &'a mut Session,
    plan: Plan,
    delay: Duration,
    /// Beside a heavy session, only the others show what a person waits for.
    counts: bool,
}

fn ms(time: Duration) -> f64 {
    time.as_secs_f64() * 1000.0
}

fn later(at: Instant, by: Duration) -> Instant {
    at.checked_add(by).unwrap_or(at)
}

/// Run `work` at fixed times. A request that is due while the last one still waits counts from
/// its planned time, so a gateway that stands still delays each request of that time.
fn open_loop(
    window: Window,
    gap: Duration,
    mut work: impl FnMut() -> io::Result<()>,
) -> io::Result<Vec<f64>> {
    let mut samples = Vec::new();
    let mut planned = window.start;
    while planned < window.end {
        let wait = planned.saturating_duration_since(Instant::now());
        thread::sleep(wait);
        // The bench itself can wake late. That delay does not come from the gateway.
        let due = if wait.is_zero() {
            planned
        } else {
            Instant::now()
        };
        work()?;
        samples.push(ms(due.elapsed()));
        planned = later(planned, gap);
    }
    Ok(samples)
}

fn get(client: &mut Client, path: &str) -> io::Result<()> {
    client.page(path)?.ok(path).map(drop)
}

/// What Companion reads when a person opens a session.
fn open(client: &mut Client, id: &str) -> io::Result<()> {
    get(client, &format!("/v1/sessions/{id}?include=resume"))?;
    get(
        client,
        &format!("/v1/sessions/{id}/transcript?limit=10&attachments=descriptors"),
    )
}

#[derive(Debug)]
struct Bench<'a> {
    model: &'a Model,
    gateway: &'a Gateway,
    turns: Mutex<u64>,
}

impl Bench<'_> {
    fn next_turn(&self) -> u64 {
        let mut turns = self
            .turns
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *turns = turns.saturating_add(1);
        *turns
    }

    fn turn(&self, session: &mut Session, plan: Plan) -> io::Result<Turn> {
        let number = self.next_turn();
        let begin = Instant::now();
        let reply = session
            .client
            .call(
                "POST",
                &format!("/v1/sessions/{}/turns", session.id),
                Some(&json!({"request": plan.prompt(number)})),
            )?
            .ok("submit turn")?
            .json()?;
        let id = at(&reply, "turn_id").clone();
        let mut texts = Texts::default();
        loop {
            let event = session.events.next()?;
            let now = micros(self.model.epoch);
            if at(&event.data, "turn_id") != &id {
                continue;
            }
            match event.kind() {
                "step.text" => {
                    texts.add(at(&event.data, "text").as_str().unwrap_or_default(), now);
                }
                "turn.completed" => {
                    let end = Instant::now();
                    return Ok(Turn::new(texts, begin, &self.model.requests(number), end));
                }
                kind @ ("turn.failed" | "turn.cancelled" | "turn.interrupted"
                | "turn.suspended") => {
                    return Err(io::Error::other(format!("{kind}: {}", event.data)));
                }
                _ => {}
            }
        }
    }

    /// Run turns until the window ends.
    fn work(&self, task: &mut Task<'_>, window: Window) -> io::Result<Samples> {
        let since = |at: Instant| {
            let time = at.saturating_duration_since(self.model.epoch);
            u64::try_from(time.as_micros()).unwrap_or(u64::MAX)
        };
        let measured = since(window.start)..since(window.end);
        thread::sleep(task.delay);
        let mut samples = Samples::default();
        while Instant::now() < window.end {
            let turn = self.turn(task.session, task.plan)?;
            let texts = turn
                .texts
                .into_iter()
                .filter(|(at, _)| measured.contains(at));
            samples.text.extend(texts.map(|(_, late)| late));
            samples.turn.push(turn.extra);
            let kind = task.plan.name();
            for (part, times) in [
                ("turn_extra", vec![turn.extra]),
                ("turn_start", vec![turn.start]),
                ("turn_step", turn.steps),
                ("turn_end", vec![turn.end]),
            ] {
                let part = samples.parts.entry(format!("{part}.{kind}"));
                part.or_default().extend(times);
            }
        }
        Ok(if task.counts {
            samples
        } else {
            Samples::default()
        })
    }

    fn probe(&self, window: Window) -> io::Result<Vec<f64>> {
        let mut client = Client::new(self.gateway.addr, None);
        open_loop(window, PROBE_GAP, || get(&mut client, "/healthz"))
    }

    fn list(&self, window: Window) -> io::Result<Vec<f64>> {
        let mut client = self.gateway.client();
        open_loop(window, LIST_GAP, || {
            get(&mut client, "/v1/sessions?limit=50")
        })
    }

    /// Open the sessions `ids` in turn, each `gap`.
    fn opens(&self, window: Window, gap: Duration, ids: &[String]) -> io::Result<Vec<f64>> {
        let mut client = self.gateway.client();
        let mut ids = ids.iter().cycle();
        open_loop(window, gap, || {
            ids.next().map_or(Ok(()), |id| open(&mut client, id))
        })
    }

    /// The CPU use, the log lines and the model requests of the window.
    fn watch(&self, window: Window) -> Seen {
        let log = self.gateway.home.join("gateway.log");
        let lines = || fs::read_to_string(&log).unwrap_or_default();
        thread::sleep(window.start.saturating_duration_since(Instant::now()));
        let before = lines().len();
        let asked = self.model.counts();
        let first = Reading::take(self.gateway.pid());
        thread::sleep(window.end.saturating_duration_since(Instant::now()));
        let used = Reading::take(self.gateway.pid()).since(&first);
        Seen {
            used,
            log: lines().get(before..).unwrap_or_default().to_owned(),
            model: self.model.counts().since(asked),
        }
    }

    /// Run the turns and the clients of one window at the same time.
    fn run(
        &self,
        tasks: Vec<Task<'_>>,
        window: Window,
        (clients, opens): (u32, u32),
        ids: &[String],
    ) -> io::Result<(Samples, Seen)> {
        thread::scope(|scope| {
            let turns: Vec<_> = tasks
                .into_iter()
                .map(|mut task| scope.spawn(move || self.work(&mut task, window)))
                .collect();
            let probe = scope.spawn(|| self.probe(window));
            let list = scope.spawn(|| self.list(window));
            let step = Duration::from_secs(1)
                .checked_div(opens)
                .unwrap_or_default();
            let readers: Vec<_> = (0..clients)
                .map(|index| {
                    let window = Window {
                        start: later(window.start, step.saturating_mul(index)),
                        ..window
                    };
                    let gap = step.saturating_mul(clients);
                    scope.spawn(move || self.opens(window, gap, ids))
                })
                .collect();
            let seen = self.watch(window);
            let mut samples = Samples {
                probe: join(probe)?,
                list: join(list)?,
                ..Samples::default()
            };
            for reader in readers {
                samples.open.extend(join(reader)?);
            }
            for turns in turns {
                let found = join(turns)?;
                samples.text.extend(found.text);
                samples.turn.extend(found.turn);
                for (name, times) in found.parts {
                    samples.parts.entry(name).or_default().extend(times);
                }
            }
            Ok((samples, seen))
        })
    }

    /// Run one cell and return its numbers and the cores that other programs used.
    fn cell(
        &self,
        cell: Cell,
        sessions: &mut [Session],
        length: Duration,
        random: &mut Random,
    ) -> io::Result<(Metrics, f64)> {
        let _busy = Busy::start(cell.scene)?;
        let start = later(Instant::now(), WARM_UP);
        let window = Window {
            start,
            end: later(start, length),
        };
        // The heavy role and the opens use the sessions with a long history.
        let (long, short) = sessions.split_at_mut(LONG);
        let ids: Vec<String> = long.iter().map(|session| session.id.clone()).collect();
        let (mut long, mut short) = (long.iter_mut(), short.iter_mut());
        let mut tasks = Vec::new();
        for plan in (0..cell.sessions).map_while(|index| cell.plan(index)) {
            let is_heavy = plan == HEAVY;
            let session = if is_heavy { long.next() } else { short.next() };
            let delay = u64::try_from(random.below(SPREAD_US)).unwrap_or(0);
            tasks.push(Task {
                session: session.ok_or_else(|| io::Error::other("Too few sessions."))?,
                plan,
                delay: Duration::from_micros(delay),
                counts: !(is_heavy && cell.scene == Scene::Heavy),
            });
        }
        let (samples, seen) = self.run(tasks, window, cell.opens(), &ids)?;
        Ok((metrics(samples, &seen), seen.used.foreign))
    }
}

fn metrics(samples: Samples, seen: &Seen) -> Metrics {
    let Seen { used, log, model } = seen;
    let mut metrics = Metrics::new();
    metrics.insert("turns".into(), count(samples.turn.len()));
    metrics.insert("model.requests".into(), f64::from(model.requests));
    metrics.insert("model.connections".into(), f64::from(model.connections));
    // An older baseline has one gateway thread and names it in another sentence.
    let stalls = ["No gateway thread was free", "gateway thread was blocked"]
        .map(|line| log.matches(line).count());
    let stalls = stalls.iter().sum();
    metrics.insert("stalls".into(), count(stalls));
    store_times(&mut metrics, log);
    for (name, list) in [
        ("probe", samples.probe),
        ("list", samples.list),
        ("open", samples.open),
        ("text", samples.text),
        ("turn_extra", samples.turn),
    ] {
        results::percentiles(&mut metrics, name, list);
    }
    for (name, list) in samples.parts {
        results::percentiles(&mut metrics, &name, list);
    }
    for (group, share) in &used.groups {
        metrics.insert(format!("cpu.{group}"), results::round(*share));
    }
    metrics.insert("cpu.gateway".into(), results::round(used.gateway));
    metrics.insert("cpu.children".into(), results::round(used.children));
    metrics
}

/// Add the store times that the gateway logged in the window: the mean and the longest.
fn store_times(metrics: &mut Metrics, log: &str) {
    let lines: Vec<Value> = log
        .lines()
        .filter_map(|line| serde_json::from_str(line.split_once("Store jobs ")?.1).ok())
        .collect();
    for kind in ["work", "reads"] {
        let values = |key| {
            lines
                .iter()
                .filter_map(move |line| at(at(line, kind), key).as_f64())
        };
        let jobs: f64 = values("jobs").sum();
        if jobs == 0.0 {
            continue;
        }
        metrics.insert(format!("store.{kind}.jobs"), jobs);
        for (name, sum, max) in [
            ("wait", "wait_ms", "wait_max_ms"),
            ("run", "run_ms", "run_max_ms"),
        ] {
            let mean = values(sum).sum::<f64>() / jobs;
            let most = values(max).fold(0.0, f64::max);
            metrics.insert(format!("store.{kind}.{name}_ms.mean"), results::round(mean));
            metrics.insert(format!("store.{kind}.{name}_ms.max"), results::round(most));
        }
    }
}

fn count(items: usize) -> f64 {
    u32::try_from(items).map_or(f64::MAX, f64::from)
}

fn join<T>(run: thread::ScopedJoinHandle<'_, io::Result<T>>) -> io::Result<T> {
    run.join()
        .unwrap_or_else(|_| Err(io::Error::other("A bench thread panicked.")))
}

/// Make the home that each repeat copies: all sessions with their history.
fn seed(setup: &Setup, model: &Model, home: &Path) -> io::Result<Vec<String>> {
    let gateway = gateway::start(home, setup)?;
    let mut client = gateway.client();
    let mut sessions = Vec::new();
    for _ in 0..SESSIONS.saturating_add(LONG) {
        let id = create_session(&mut client, &gateway.root())?;
        let events = session_events(&gateway, &mut client, &id)?;
        let client = gateway.client();
        sessions.push(Session { id, client, events });
    }
    let bench = Bench {
        model,
        gateway: &gateway,
        turns: Mutex::default(),
    };
    let fast = |steps| Plan {
        steps,
        pieces: 2,
        gap_us: 0,
        first_us: 0,
        output: 8_000,
    };
    thread::scope(|scope| {
        let mut work = Vec::new();
        for (index, session) in sessions.iter_mut().enumerate() {
            let bench = &bench;
            let (turns, steps) = if index < LONG { (6, 10) } else { (2, 6) };
            work.push(scope.spawn(move || {
                (0..turns).try_for_each(|_| bench.turn(session, fast(steps)).map(drop))
            }));
        }
        work.into_iter().try_for_each(join)
    })?;
    let ids = sessions.into_iter().map(|session| session.id).collect();
    gateway.stop();
    Ok(ids)
}

/// One repeat: a new gateway on a copy of the seeded home, and each cell once.
fn repeat(
    side: &mut Side,
    model: &Model,
    cells: &[Cell],
    length: Duration,
    random: &mut Random,
) -> io::Result<()> {
    let home = temp_home("load")?;
    fs::remove_dir_all(&home)?;
    gateway::clone_tree(&side.home, &home)?;
    let gateway = gateway::start(&home, &side.setup)?;
    let mut client = gateway.client();
    let mut sessions = Vec::new();
    for id in &side.sessions {
        let events = session_events(&gateway, &mut client, id)?;
        let (id, client) = (id.clone(), gateway.client());
        sessions.push(Session { id, client, events });
    }
    let bench = Bench {
        model,
        gateway: &gateway,
        turns: Mutex::default(),
    };
    // Start each runtime before the first cell.
    let first = Plan { steps: 2, ..TOOLS };
    thread::scope(|scope| {
        let runs: Vec<_> = sessions
            .iter_mut()
            .map(|session| scope.spawn(|| bench.turn(session, first).map(drop)))
            .collect();
        runs.into_iter().try_for_each(join)
    })?;
    let mut cells = cells.to_vec();
    random.shuffle(&mut cells);
    let limit = FOREIGN_SHARE * count(cores());
    for cell in cells {
        for _ in 0..TRIES {
            machine::wait_for_quiet(limit, QUIET_WAIT);
            let (metrics, foreign) = bench.cell(cell, &mut sessions, length, random)?;
            let valid = foreign <= limit;
            let rows = side.found.entry(cell.name()).or_default();
            rows.push(results::row(valid, foreign, &metrics));
            if valid {
                break;
            }
        }
    }
    gateway.stop();
    fs::remove_dir_all(&home)
}

fn command_text(program: &str, args: &[&str]) -> String {
    let output = Command::new(program).args(args).output();
    output.map_or_else(
        |_| String::new(),
        |output| String::from_utf8_lossy(&output.stdout).trim().to_owned(),
    )
}

fn machine() -> String {
    let name = if cfg!(target_os = "macos") {
        command_text("sysctl", &["-n", "machdep.cpu.brand_string"])
    } else {
        let text = fs::read_to_string("/proc/cpuinfo").unwrap_or_default();
        let line = text.lines().find(|line| line.starts_with("model name"));
        line.unwrap_or_default().to_owned()
    };
    format!("{name}, {} cores, {}", cores(), std::env::consts::OS)
}

/// One measured binary with its seeded home.
#[derive(Debug)]
struct Side {
    setup: Setup,
    home: PathBuf,
    sessions: Vec<String>,
    /// The repeats of each cell.
    found: BTreeMap<String, Vec<Value>>,
    /// The load average before each repeat.
    loads: Vec<f64>,
}

impl Side {
    fn new(options: &Options, binary: &Path, model: &Model, index: usize) -> io::Result<Self> {
        let setup = Setup {
            binary: binary.to_owned(),
            runtimes: options.runtimes.clone(),
            resources: options.resources.clone(),
            provider: model.addr,
            store_metrics: true,
        };
        let home = temp_home(&format!("seed-{index}"))?;
        let sessions = seed(&setup, model, &home)?;
        for name in ["r", "t", "gateway.log"] {
            let path = home.join(name);
            fs::remove_dir_all(&path)
                .or_else(|_| fs::remove_file(&path))
                .unwrap_or_default();
        }
        Ok(Self {
            setup,
            home,
            sessions,
            found: BTreeMap::new(),
            loads: Vec::new(),
        })
    }

    /// Whether a cell has too few valid repeats and can still get more.
    fn needs(&self, cell: Cell, repeats: usize) -> bool {
        let Some(runs) = self.found.get(&cell.name()) else {
            return true;
        };
        let valid = runs.iter().filter(|run| at(run, "valid") == true).count();
        valid < repeats && runs.len() < MOST_RUNS
    }

    fn json(&self, options: &Options) -> Value {
        let cells: BTreeMap<_, _> = self
            .found
            .iter()
            .map(|(name, runs)| (name, json!({"runs": runs})))
            .collect();
        let binary = &self.setup.binary;
        let profile = binary.parent().and_then(Path::file_name);
        let commit = options
            .commit
            .clone()
            .unwrap_or_else(|| command_text("git", &["describe", "--always", "--dirty"]));
        json!({
            "version": VERSION,
            "machine": machine(),
            "seed": options.seed,
            "window_ms": u64::try_from(options.load.window().as_millis()).unwrap_or(0),
            "build": build_id(binary),
            "profile": profile.map(|name| name.to_string_lossy()),
            "commit": commit,
            "date": command_text("date", &["-u", "+%Y-%m-%dT%H:%MZ"]),
            "load_before": self.loads,
            "cells": cells,
        })
    }
}

/// Measure `binaries` in turns, so that a slow minute of the computer slows all of them.
fn measure(options: &Options, binaries: &[PathBuf]) -> io::Result<Vec<Value>> {
    let mut cells = cells(options.load);
    cells.retain(|cell| options.only.is_empty() || options.only.contains(&cell.name()));
    let model = Model::start()?;
    let mut random = Random(options.seed.max(1));
    let mut sides = Vec::new();
    for (index, binary) in binaries.iter().enumerate() {
        sides.push(Side::new(options, binary, &model, index)?);
    }
    let mut order: Vec<usize> = (0..sides.len()).collect();
    let repeats = options.repeats.unwrap_or(REPEATS);
    // After the repeats, run the cells that still have too few valid ones again.
    for number in 0..repeats.max(MOST_RUNS) {
        if number >= repeats {
            cells.retain(|cell| sides.iter().any(|side| side.needs(*cell, repeats)));
        }
        if cells.is_empty() {
            break;
        }
        random.shuffle(&mut order);
        for index in &order {
            let Some(side) = sides.get_mut(*index) else {
                continue;
            };
            say(format_args!(
                "repeat {number}: {}",
                side.setup.binary.display()
            ));
            side.loads.push(machine::load());
            repeat(side, &model, &cells, options.load.window(), &mut random)?;
        }
    }
    for side in &sides {
        fs::remove_dir_all(&side.home)?;
    }
    Ok(sides.iter().map(|side| side.json(options)).collect())
}

pub(super) fn run(options: &Options) -> io::Result<()> {
    let mut binaries = vec![options.vis.clone()];
    binaries.extend(options.baseline.clone());
    let runs = measure(options, &binaries)?;
    for run in &runs {
        say(format_args!("{}", results::table(run)));
    }
    let new = runs.first().unwrap_or(&Value::Null);
    if let Some(path) = &options.json {
        write(path, new)?;
    }
    if let Some(old) = runs.get(1) {
        if let Some(path) = &options.json {
            write(&path.with_extension("baseline.json"), old)?;
        }
        say(format_args!("{}", results::compare(old, new)?));
    }
    Ok(())
}

fn write(path: &Path, run: &Value) -> io::Result<()> {
    // One line for each cell keeps the file small and its diffs readable.
    let mut text = serde_json::to_string(run)
        .map_err(io::Error::other)?
        .replace("{\"runs\"", "\n{\"runs\"");
    text.push('\n');
    fs::write(path, text)
}

/// `vis-bench load-compare <old.json> <new.json>`
pub(super) fn compare(paths: &[&str]) -> io::Result<()> {
    let [old, new] = paths else {
        return Err(io::Error::other(
            "usage: vis-bench load-compare <old.json> <new.json>",
        ));
    };
    let (old, new) = (
        results::read(Path::new(old))?,
        results::read(Path::new(new))?,
    );
    say(format_args!("{}", results::compare(&old, &new)?));
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_stall_counts_for_each_request_that_was_due() {
        let start = Instant::now();
        let window = Window {
            start,
            end: later(start, Duration::from_millis(100)),
        };
        let mut calls = 0;
        let samples = open_loop(window, Duration::from_millis(10), || {
            calls += 1;
            // The second request stands still for 60 ms. The next ones were due in that time.
            thread::sleep(Duration::from_millis(if calls == 2 { 60 } else { 0 }));
            Ok(())
        })
        .unwrap();
        assert_eq!(samples.len(), 10);
        assert!(
            samples.iter().filter(|late| **late > 9.0).count() >= 5,
            "{samples:?}"
        );
    }

    #[test]
    fn a_turn_has_the_time_before_between_and_after_the_requests() {
        let begin = Instant::now();
        let at = |ms| later(begin, Duration::from_millis(ms));
        let requests = vec![(at(3), at(100)), (at(107), at(200)), (at(211), at(300))];
        let turn = Turn::new(Texts::default(), begin, &requests, at(302));
        assert_eq!((turn.start, turn.end, turn.extra), (3.0, 2.0, 23.0));
        assert_eq!(turn.steps, [7.0, 11.0]);
    }

    #[test]
    fn store_lines_give_the_mean_and_the_longest_time() {
        let mut metrics = Metrics::new();
        let line = |jobs, wait, max| {
            format!(
                "time Store jobs {{\"work\":{{\"jobs\":{jobs},\"wait_ms\":{wait},\"wait_max_ms\":{max}}}}}\n"
            )
        };
        store_times(&mut metrics, &(line(1, 5, 5) + "other\n" + &line(3, 3, 2)));
        assert_eq!(metrics["store.work.wait_ms.mean"], 2.0);
        assert_eq!(metrics["store.work.wait_ms.max"], 5.0);
        assert!(!metrics.contains_key("store.reads.jobs"));
    }

    #[test]
    fn the_order_repeats_with_the_seed() {
        let order = |seed| {
            let mut items: Vec<usize> = (0..20).collect();
            Random(seed).shuffle(&mut items);
            items
        };
        assert_eq!(order(1), order(1));
        assert_ne!(order(1), order(2));
    }

    #[test]
    fn each_cell_has_enough_sessions() {
        let all = [Scale::Short, Scale::Long, Scale::Busy];
        for cell in all.into_iter().flat_map(cells) {
            let plans = (0..cell.sessions).filter_map(|index| cell.plan(index));
            let (heavy, other): (Vec<_>, Vec<_>) = plans.partition(|plan| *plan == HEAVY);
            assert!(heavy.len() <= LONG && other.len() <= SESSIONS, "{cell:?}");
        }
    }
}
