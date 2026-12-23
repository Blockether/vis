//! Time the waits that a person sees, against a release gateway on loopback.
//!
//!   cargo run --bin vis-bench -- store --vis <bin> --runtimes <dir> --resources <dir>
//!                                     --out <dir> [--sessions N] [--events N,..]
//!   cargo run --bin vis-bench -- run --vis <bin> --runtimes <dir> --resources <dir>
//!                                   [--store <dir>] [--quick] [--json <file>]
//!                                   [--check <thresholds.json>] [--only a,b]
//!                                   [--baseline <older bin>]
//!   cargo run --bin vis-bench -- load --vis <bin> --runtimes <dir> --resources <dir>
//!                                    [--json <file>] [--long | --busy] [--repeats N] [--seed N]
//!                                    [--commit <text>] [--baseline <older bin>] [--only a,b]
//!   cargo run --bin vis-bench -- load-compare <old.json> <new.json>
//!
//! `--runtimes` is a runtime package store and `--resources` the jail resources,
//! as `tools/stage-linux-jail-test` stages them. The bench never reads `~/.vis`.
//!
//! The provider is a loopback fixture that answers at once, so each number is
//! gateway time, not model time. Each gateway gets a private home and port.
//! `--baseline` also times an older binary in turns with `--vis` on the same host
//! and fails when a metric of `--check` is much slower in two comparisons.
//! `bench store` makes a large store once; `bench run` uses a copy of it.

mod compare;
mod gateway;
mod http;
mod load;
mod provider;

use std::collections::BTreeMap;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use serde_json::{Value, json};

use gateway::{Gateway, Setup};
use http::{Client, Events, at};
use provider::{ANSWER, HOLD, Provider, TOOL, TOOL_ANSWER};

/// The default runtime of the distribution, read once at start.
static RUNTIME: std::sync::OnceLock<String> = std::sync::OnceLock::new();

fn runtime_id() -> &'static str {
    RUNTIME.get().map_or("", String::as_str)
}

fn read_runtime(root: &Path) -> io::Result<()> {
    let path = root.join("contract/engine/resources/META-INF/vis/distribution.json");
    let value: Value = serde_json::from_slice(&fs::read(path)?).map_err(io::Error::other)?;
    let id = at(&value, "runtime")
        .as_str()
        .ok_or_else(|| io::Error::other("distribution.json has no runtime"))?;
    let _ = RUNTIME.set(id.to_owned());
    Ok(())
}

const USAGE: &str = "usage: vis-bench store|run|load|load-compare [options]";
const STORE_FILE: &str = "bench-store.json";

#[derive(Debug, Default)]
struct Options {
    vis: PathBuf,
    runtimes: Option<PathBuf>,
    resources: Option<PathBuf>,
    store: Option<PathBuf>,
    out: Option<PathBuf>,
    json: Option<PathBuf>,
    check: Option<PathBuf>,
    baseline: Option<PathBuf>,
    only: Vec<String>,
    quick: bool,
    /// The options of `load`.
    load: load::Scale,
    repeats: Option<usize>,
    seed: u64,
    commit: Option<String>,
    sessions: usize,
    events: Vec<usize>,
}

pub(crate) fn run(root: &Path, args: &[&str]) -> io::Result<()> {
    let (command, rest) = args.split_first().ok_or_else(|| io::Error::other(USAGE))?;
    if *command == "load-compare" {
        return load::compare(rest);
    }
    let options = parse(root, rest)?;
    read_runtime(root)?;
    match *command {
        "store" => make_store(&options),
        "run" if options.baseline.is_some() && options.check.is_none() => Err(io::Error::other(
            "--baseline needs --check <thresholds.json>",
        )),
        "run" => run_all(&options),
        "load" => load::run(&options),
        _ => Err(io::Error::other(USAGE)),
    }
}

fn parse(root: &Path, args: &[&str]) -> io::Result<Options> {
    let mut options = Options {
        vis: vis_dev::build_dir(root).join("release/vis"),
        seed: 1,
        sessions: 10_000,
        events: vec![1_000, 10_000, 100_000],
        ..Options::default()
    };
    let mut args = args.iter();
    while let Some(flag) = args.next() {
        match *flag {
            "--quick" => options.quick = true,
            "--long" => options.load = load::Scale::Long,
            "--busy" => options.load = load::Scale::Busy,
            _ => {}
        }
        if matches!(*flag, "--quick" | "--long" | "--busy") {
            continue;
        }
        let value = args
            .next()
            .ok_or_else(|| io::Error::other(format!("{flag} needs a value")))?;
        let path = PathBuf::from(value);
        match *flag {
            "--vis" => options.vis = path,
            "--runtimes" => options.runtimes = Some(path),
            "--resources" => options.resources = Some(path),
            "--store" => options.store = Some(path),
            "--out" => options.out = Some(path),
            "--json" => options.json = Some(path),
            "--check" => options.check = Some(path),
            "--baseline" => options.baseline = Some(path),
            "--only" => options.only = value.split(',').map(str::to_owned).collect(),
            "--repeats" => options.repeats = Some(number(value)?),
            "--seed" => options.seed = value.parse().map_err(io::Error::other)?,
            "--commit" => options.commit = Some((*value).to_owned()),
            "--sessions" => options.sessions = number(value)?,
            "--events" => {
                options.events = value.split(',').map(number).collect::<io::Result<_>>()?;
            }
            _ => return Err(io::Error::other(format!("unknown option {flag}"))),
        }
    }
    options.vis = options.vis.canonicalize()?;
    let (Some(runtimes), Some(resources)) = (&options.runtimes, &options.resources) else {
        return Err(io::Error::other(
            "bench needs --runtimes <runtime package store> and --resources <jail resources>",
        ));
    };
    options.runtimes = Some(runtimes.canonicalize()?);
    options.resources = Some(resources.canonicalize()?);
    Ok(options)
}

fn number(text: &str) -> io::Result<usize> {
    text.parse()
        .map_err(|_| io::Error::other(format!("not a number: {text}")))
}

fn temp_home(label: &str) -> io::Result<PathBuf> {
    let base = std::env::var_os("VIS_BENCH_TMP")
        .map_or_else(std::env::temp_dir, PathBuf::from)
        .join(format!("vis-bench-{}-{label}", std::process::id()));
    let _ = fs::remove_dir_all(&base);
    fs::create_dir_all(&base)?;
    base.canonicalize()
}

/// Samples of one scenario, in milliseconds.
#[derive(Debug, Default)]
struct Samples(Vec<f64>);

impl Samples {
    fn add(&mut self, elapsed: Duration) {
        self.0.push(elapsed.as_secs_f64() * 1000.0);
    }

    fn time<T>(&mut self, work: impl FnOnce() -> io::Result<T>) -> io::Result<T> {
        let began = Instant::now();
        let value = work()?;
        self.add(began.elapsed());
        Ok(value)
    }

    fn stats(&self) -> Value {
        let mut sorted = self.0.clone();
        sorted.sort_by(f64::total_cmp);
        let p95 = sorted
            .get(
                sorted
                    .len()
                    .saturating_mul(95)
                    .div_ceil(100)
                    .saturating_sub(1),
            )
            .copied()
            .unwrap_or(0.0);
        let middle = sorted.len() / 2;
        let high = sorted.get(middle).copied().unwrap_or(0.0);
        let p50 = match middle.checked_sub(1).and_then(|low| sorted.get(low)) {
            Some(low) if sorted.len().is_multiple_of(2) => f64::midpoint(*low, high),
            _ => high,
        };
        json!({"n": sorted.len(), "p50": round(p50), "p95": round(p95),
               "min": round(sorted.first().copied().unwrap_or(0.0)),
               "max": round(sorted.last().copied().unwrap_or(0.0))})
    }
}

fn round(value: f64) -> f64 {
    (value * 1000.0).round() / 1000.0
}

#[derive(Debug, Default)]
struct Report(BTreeMap<String, Value>);

impl Report {
    fn put(&mut self, name: &str, samples: &Samples, note: &Value) {
        let mut row = samples.stats();
        if let (Some(row), Some(note)) = (row.as_object_mut(), note.as_object()) {
            row.extend(note.clone());
        }
        say(format_args!("{name:<34} {row}"));
        self.0.insert(name.to_owned(), row);
    }
}

/// Write one line of progress to stderr.
fn say(line: std::fmt::Arguments<'_>) {
    use std::io::Write as _;
    let _ = writeln!(io::stderr().lock(), "{line}");
}

fn wanted(options: &Options, group: &str) -> bool {
    options.only.is_empty() || options.only.iter().any(|name| name == group)
}

fn run_all(options: &Options) -> io::Result<()> {
    let report = measure(options, &options.vis)?;
    let mut output = json!({
        "binary": options.vis,
        "build": build_id(&options.vis),
        "host": format!("{}-{}", std::env::consts::ARCH, std::env::consts::OS),
        "quick": options.quick,
        "results": report.0,
    });
    let absolute = options
        .check
        .as_ref()
        .map_or(Ok(()), |path| check(path, &output));
    let relative = match (&options.baseline, &options.check) {
        (Some(baseline), Some(limits)) if absolute.is_ok() => {
            compare::run(options, baseline, limits, &mut output)
        }
        _ => Ok(()),
    };
    if let Some(path) = &options.json {
        fs::write(
            path,
            serde_json::to_vec_pretty(&output).map_err(io::Error::other)?,
        )?;
    }
    absolute.and(relative)
}

/// Time each wanted group of one gateway binary.
fn measure(options: &Options, binary: &Path) -> io::Result<Report> {
    let provider = Provider::start()?;
    let setup = Setup {
        binary: binary.to_path_buf(),
        runtimes: options.runtimes.clone(),
        resources: options.resources.clone(),
        provider: provider.addr,
        store_metrics: false,
    };
    let reps = if options.quick { 5 } else { 20 };
    let mut report = Report::default();
    if wanted(options, "cold") {
        cold(&setup, reps.min(10), &mut report)?;
    }
    if ["session", "turn", "queue", "reads"]
        .iter()
        .any(|group| wanted(options, group))
    {
        let home = temp_home("warm")?;
        let gateway = gateway::start(&home, &setup)?;
        let result = warm(&gateway, &provider, options, reps, &mut report);
        gateway.stop();
        let _ = fs::remove_dir_all(&home);
        result?;
    }
    if let Some(store) = &options.store
        && ["big", "attach", "list"].iter().any(|g| wanted(options, g))
    {
        big(&setup, store, options, reps, &mut report)?;
    }
    Ok(report)
}

fn build_id(binary: &Path) -> String {
    std::process::Command::new(binary)
        .arg("--version")
        .output()
        .map(|out| String::from_utf8_lossy(&out.stdout).trim().to_owned())
        .unwrap_or_default()
}

fn cold(setup: &Setup, reps: usize, report: &mut Report) -> io::Result<()> {
    let (mut listening, mut healthy, mut ready) =
        (Samples::default(), Samples::default(), Samples::default());
    for index in 0..reps {
        let home = temp_home(&format!("cold-{index}"))?;
        let gateway = gateway::start(&home, setup)?;
        listening.add(gateway.listening);
        healthy.add(gateway.healthy);
        ready.add(gateway.ready);
        gateway.stop();
        let _ = fs::remove_dir_all(&home);
    }
    report.put("cold.listening", &listening, &json!({}));
    report.put("cold.healthz", &healthy, &json!({}));
    report.put("cold.ready", &ready, &json!({}));
    Ok(())
}

fn create_session(client: &mut Client, root: &Path) -> io::Result<String> {
    let body = json!({"channel": "web", "root": root, "runtime_id": runtime_id()});
    let reply = client
        .call("POST", "/v1/sessions", Some(&body))?
        .ok("create session")?;
    at(&reply.json()?, "id")
        .as_str()
        .map(str::to_owned)
        .ok_or_else(|| io::Error::other("the new session has no id"))
}

fn session_cursor(client: &mut Client, sid: &str) -> io::Result<u64> {
    let reply = client.call("GET", &format!("/v1/sessions/{sid}?include=resume"), None)?;
    let row = reply.ok("session cursor")?.json()?;
    at(at(&row, "attach"), "cursor")
        .as_u64()
        .ok_or_else(|| io::Error::other("the session has no attach cursor"))
}

fn session_events(gateway: &Gateway, client: &mut Client, sid: &str) -> io::Result<Events> {
    let seq = session_cursor(client, sid)?;
    let mut events = gateway
        .client()
        .stream(&format!("/v1/events?sids={sid}:{seq}"))?;
    events.until(|event| event.kind() == "subscription.ready")?;
    Ok(events)
}

/// Submit a turn. Return the time to the first streamed text and to the final event.
fn turn(
    client: &mut Client,
    events: &mut Events,
    sid: &str,
    prompt: &str,
    answer: &str,
) -> io::Result<(Duration, Duration)> {
    let began = Instant::now();
    let reply = client
        .call(
            "POST",
            &format!("/v1/sessions/{sid}/turns"),
            Some(&json!({"request": prompt})),
        )?
        .ok("submit turn")?;
    let id = at(&reply.json()?, "turn_id")
        .as_str()
        .unwrap_or_default()
        .to_owned();
    let mut first = None;
    loop {
        let event = events.next()?;
        if at(&event.data, "turn_id").as_str() != Some(&id) {
            continue;
        }
        let kind = event.kind();
        if first.is_none() && kind == "step.text" && at(&event.data, "field") == "assistant_prose" {
            first = Some(began.elapsed());
        }
        if kind == "turn.completed" {
            let total = began.elapsed();
            if !at(&event.data, "content").to_string().contains(answer) {
                return Err(io::Error::other(format!(
                    "unexpected answer: {}",
                    event.data
                )));
            }
            return Ok((first.unwrap_or(total), total));
        }
        if matches!(
            kind,
            "turn.failed" | "turn.cancelled" | "turn.interrupted" | "turn.suspended"
        ) {
            return Err(io::Error::other(format!("{kind}: {}", event.data)));
        }
    }
}

fn warm(
    gateway: &Gateway,
    provider: &Provider,
    options: &Options,
    reps: usize,
    report: &mut Report,
) -> io::Result<()> {
    let mut client = gateway.client();
    let root = gateway.root();
    // The first session pays one-time work; time it on its own.
    let mut first = Samples::default();
    let sid = first.time(|| create_session(&mut client, &root))?;
    report.put("session.create.first", &first, &json!({}));
    if wanted(options, "session") {
        let mut create = Samples::default();
        for _ in 0..reps {
            create.time(|| create_session(&mut client, &root))?;
        }
        report.put("session.create", &create, &json!({}));
    }
    if wanted(options, "turn") {
        turns(gateway, &mut client, &root, &sid, reps, report)?;
    }
    if wanted(options, "queue") {
        queue(gateway, provider, &mut client, &root, reps, report)?;
    }
    if wanted(options, "reads") {
        for (name, path) in [
            ("read.healthz", "/healthz".to_owned()),
            ("read.settings", "/v1/settings".to_owned()),
            ("read.capabilities", "/v1/capabilities".to_owned()),
            ("read.session", format!("/v1/sessions/{sid}")),
        ] {
            let mut samples = Samples::default();
            for _ in 0..reps.saturating_mul(5) {
                samples.time(|| client.call("GET", &path, None)?.ok(name))?;
            }
            report.put(name, &samples, &json!({}));
        }
    }
    Ok(())
}

/// Text and tool turns: the first in a new session, then more in one session.
fn turns(
    gateway: &Gateway,
    client: &mut Client,
    root: &Path,
    sid: &str,
    reps: usize,
    report: &mut Report,
) -> io::Result<()> {
    let (mut ttft, mut total) = (Samples::default(), Samples::default());
    for _ in 0..reps.min(10) {
        let sid = create_session(client, root)?;
        let mut events = session_events(gateway, client, &sid)?;
        let (first, done) = turn(client, &mut events, &sid, "Say hello.", ANSWER)?;
        ttft.add(first);
        total.add(done);
    }
    report.put("turn.first_in_session.ttft", &ttft, &json!({}));
    report.put("turn.first_in_session.total", &total, &json!({}));
    let mut tool = Samples::default();
    for index in 0..reps.min(5) {
        let sid = create_session(client, root)?;
        let mut events = session_events(gateway, client, &sid)?;
        let prompt = format!("{TOOL} Print six times seven, session {index}.");
        tool.add(turn(client, &mut events, &sid, &prompt, TOOL_ANSWER)?.1);
    }
    report.put("turn.tool.first_in_session", &tool, &json!({}));
    let mut events = session_events(gateway, client, sid)?;
    let (mut ttft, mut total) = (Samples::default(), Samples::default());
    for index in 0..reps.saturating_mul(2) {
        let (first, done) = turn(
            client,
            &mut events,
            sid,
            &format!("Say hello {index}."),
            ANSWER,
        )?;
        ttft.add(first);
        total.add(done);
    }
    report.put("turn.text.ttft", &ttft, &json!({}));
    report.put("turn.text.total", &total, &json!({}));
    let mut tool = Samples::default();
    for index in 0..reps {
        let prompt = format!("{TOOL} Print six times seven, call {index}.");
        let (_, done) = turn(client, &mut events, sid, &prompt, TOOL_ANSWER)?;
        tool.add(done);
    }
    report.put("turn.tool.total", &tool, &json!({}));
    Ok(())
}

/// Hold one turn at the provider, then time queue writes behind it.
fn queue(
    gateway: &Gateway,
    provider: &Provider,
    client: &mut Client,
    root: &Path,
    reps: usize,
    report: &mut Report,
) -> io::Result<()> {
    let sid = create_session(client, root)?;
    let mut events = session_events(gateway, client, &sid)?;
    let path = format!("/v1/sessions/{sid}/turns");
    client
        .call(
            "POST",
            &path,
            Some(&json!({"request": format!("{HOLD} Wait.")})),
        )?
        .ok("held turn")?;
    events.until(|event| event.kind() == "turn.progress")?;
    let (mut add, mut list, mut remove) =
        (Samples::default(), Samples::default(), Samples::default());
    let mut queued = Vec::new();
    for index in 0..reps {
        let body = json!({"request": format!("Queued {index}.")});
        let reply = add.time(|| client.call("POST", &path, Some(&body))?.ok("queue turn"))?;
        queued.push(
            at(&reply.json()?, "turn_id")
                .as_str()
                .unwrap_or_default()
                .to_owned(),
        );
    }
    for _ in 0..reps {
        list.time(|| {
            client
                .call("GET", &format!("{path}?status=queued"), None)?
                .ok("list queue")
        })?;
    }
    for id in queued.iter().skip(1) {
        remove.time(|| {
            client
                .call("DELETE", &format!("{path}/{id}"), None)?
                .ok("delete queued")
        })?;
    }
    provider.release();
    // The held turn and the one queued turn left finish.
    let mut done = 0_usize;
    while done < 2 {
        let event = events.next()?;
        if matches!(
            event.kind(),
            "turn.completed" | "turn.failed" | "turn.cancelled" | "turn.interrupted"
        ) {
            done = done.saturating_add(1);
        }
    }
    report.put("queue.add", &add, &json!({}));
    report.put("queue.list", &list, &json!({}));
    report.put("queue.delete", &remove, &json!({}));
    Ok(())
}

fn big(
    setup: &Setup,
    store: &Path,
    options: &Options,
    reps: usize,
    report: &mut Report,
) -> io::Result<()> {
    let manifest: Value =
        serde_json::from_slice(&fs::read(store.join(STORE_FILE))?).map_err(io::Error::other)?;
    let home = temp_home("big")?;
    fs::remove_dir_all(&home)?;
    gateway::clone_tree(store, &home)?;
    let gateway = gateway::start(&home, setup)?;
    let (mut healthy, mut ready) = (Samples::default(), Samples::default());
    healthy.add(gateway.healthy);
    ready.add(gateway.ready);
    report.put(
        "big.cold.healthz",
        &healthy,
        &json!({"sessions": at(&manifest, "sessions")}),
    );
    report.put(
        "big.cold.ready",
        &ready,
        &json!({"sessions": at(&manifest, "sessions")}),
    );
    let result = (|| {
        let mut client = gateway.client();
        if wanted(options, "big") || wanted(options, "list") {
            big_lists(&mut client, reps, report)?;
        }
        if wanted(options, "big") || wanted(options, "attach") {
            let histories = at(&manifest, "histories")
                .as_array()
                .map_or(&[][..], Vec::as_slice);
            for row in histories {
                big_history(&gateway, &mut client, row, options, reps, report)?;
            }
        }
        Ok(())
    })();
    gateway.stop();
    let _ = fs::remove_dir_all(&home);
    result
}

fn big_lists(client: &mut Client, reps: usize, report: &mut Report) -> io::Result<()> {
    for (name, path) in [
        ("big.sessions.list50", "/v1/sessions?limit=50"),
        (
            "big.sessions.search50",
            "/v1/sessions/actions/search?q=&limit=50",
        ),
        ("big.sessions.list_all", "/v1/sessions"),
    ] {
        let mut samples = Samples::default();
        let mut bytes = 0;
        for _ in 0..reps {
            let reply = samples.time(|| client.call("GET", path, None)?.ok(name))?;
            bytes = reply.body.len();
        }
        report.put(name, &samples, &json!({"bytes": bytes}));
    }
    Ok(())
}

/// Attach to one long history, read it, and run text turns at its end.
fn big_history(
    gateway: &Gateway,
    client: &mut Client,
    row: &Value,
    options: &Options,
    reps: usize,
    report: &mut Report,
) -> io::Result<()> {
    let (Some(sid), Some(events)) = (at(row, "sid").as_str(), at(row, "events").as_u64()) else {
        return Ok(());
    };
    if options.quick && events > 20_000 {
        return Ok(());
    }
    attach(gateway, client, sid, events, reps, report)?;
    let mut stream = session_events(gateway, client, sid)?;
    let mut total = Samples::default();
    for _ in 0..reps.min(5) {
        let prompt = "Say that the benchmark is complete.";
        total.add(turn(client, &mut stream, sid, prompt, ANSWER)?.1);
    }
    report.put(&format!("big.turn.{events}"), &total, &json!({}));
    Ok(())
}

/// Time what a client does to open a stored session: attach and the first transcript page.
fn attach(
    gateway: &Gateway,
    client: &mut Client,
    sid: &str,
    events: u64,
    reps: usize,
    report: &mut Report,
) -> io::Result<()> {
    let (mut attached, mut transcript, mut turns) =
        (Samples::default(), Samples::default(), Samples::default());
    let (mut page, mut all) = (0, 0);
    for _ in 0..reps.min(10) {
        let mut stream = gateway
            .client()
            .stream("/v1/attach?fleet=true&app_patches=elided&app_opens=summary")?;
        let ready = stream.until(|event| event.kind() == "stream.ready")?;
        let control = format!(
            "/v1/attach/{}",
            at(&ready.data, "stream_id").as_str().unwrap_or_default()
        );
        let body = json!({"attach": [{"session_id": sid, "attach_id": 1}]});
        let began = Instant::now();
        client.call("POST", &control, Some(&body))?.ok("attach")?;
        stream.until(|event| event.kind() == "session.attached")?;
        attached.add(began.elapsed());
        page = transcript
            .time(|| {
                client
                    .call(
                        "GET",
                        &format!("/v1/sessions/{sid}/transcript?limit=10&attachments=descriptors"),
                        None,
                    )?
                    .ok("transcript")
            })?
            .body
            .len();
        all = turns
            .time(|| {
                client
                    .call("GET", &format!("/v1/sessions/{sid}/turns"), None)?
                    .ok("turns")
            })?
            .body
            .len();
    }
    let label = match events {
        n if n >= 1_000_000 => format!("{}m", n / 1_000_000),
        n if n >= 1_000 => format!("{}k", n / 1_000),
        n => n.to_string(),
    };
    report.put(
        &format!("attach.{label}.attached"),
        &attached,
        &json!({"events": events}),
    );
    report.put(
        &format!("attach.{label}.transcript10"),
        &transcript,
        &json!({"events": events, "bytes": page}),
    );
    report.put(
        &format!("attach.{label}.turns_all"),
        &turns,
        &json!({"events": events, "bytes": all}),
    );
    Ok(())
}

/// Fail when a p50 is above its limit. The limits are loose on purpose:
/// they find a large regression, not noise on a shared runner.
fn check(path: &Path, output: &Value) -> io::Result<()> {
    let limits: Value = serde_json::from_slice(&fs::read(path)?).map_err(io::Error::other)?;
    let mut failed = Vec::new();
    for (name, limit) in at(&limits, "p50_ms").as_object().into_iter().flatten() {
        let Some(row) = at(output, "results").get(name) else {
            failed.push(format!("{name}: no result"));
            continue;
        };
        let (value, limit) = (
            at(row, "p50").as_f64().unwrap_or(0.0),
            limit.as_f64().unwrap_or(0.0),
        );
        if value > limit {
            failed.push(format!("{name}: p50 {value} ms > {limit} ms"));
        }
    }
    if failed.is_empty() {
        say(format_args!(
            "bench: every p50 is in its limit ({})",
            path.display()
        ));
        Ok(())
    } else {
        Err(io::Error::other(format!(
            "bench: slower than the limit:\n{}",
            failed.join("\n")
        )))
    }
}

/// Make a store home with many sessions and some long histories, through the API.
fn make_store(options: &Options) -> io::Result<()> {
    let out = options
        .out
        .clone()
        .ok_or_else(|| io::Error::other("bench store needs --out <dir>"))?;
    if out.exists() {
        return Err(io::Error::other(format!("{} exists", out.display())));
    }
    fs::create_dir_all(&out)?;
    let out = out.canonicalize()?;
    let provider = Provider::start()?;
    let setup = Setup {
        binary: options.vis.clone(),
        runtimes: options.runtimes.clone(),
        resources: options.resources.clone(),
        provider: provider.addr,
        store_metrics: false,
    };
    let gateway = gateway::start(&out, &setup)?;
    let result = fill(&gateway, options);
    gateway.stop();
    let manifest = result?;
    // Keep only the state; each run makes new folders around it.
    for name in ["u", "r", "t", "gateway.log"] {
        let path = out.join(name);
        let _ = fs::remove_dir_all(&path).or_else(|_| fs::remove_file(&path));
    }
    fs::write(
        out.join(STORE_FILE),
        serde_json::to_vec_pretty(&manifest).map_err(io::Error::other)?,
    )?;
    say(format_args!("bench store: {}", out.display()));
    Ok(())
}

fn fill(gateway: &Gateway, options: &Options) -> io::Result<Value> {
    let mut client = gateway.client();
    let root = gateway.root();
    let mut histories = Vec::new();
    for &target in &options.events {
        let sid = create_session(&mut client, &root)?;
        let mut events = session_events(gateway, &mut client, &sid)?;
        let mut seq = 0;
        let mut turns = 0_u64;
        let began = Instant::now();
        while seq < u64::try_from(target).unwrap_or(u64::MAX) {
            // One tool turn in ten, as in a real session.
            let (prompt, answer) = if turns % 10 == 9 {
                (
                    format!("{TOOL} Print six times seven, turn {turns}."),
                    TOOL_ANSWER,
                )
            } else {
                (format!("Answer the stored question {turns}."), ANSWER)
            };
            turn(&mut client, &mut events, &sid, &prompt, answer)?;
            turns = turns.saturating_add(1);
            seq = session_cursor(&mut client, &sid)?;
        }
        say(format_args!(
            "history {sid}: {turns} turns, {seq} events, {:?}",
            began.elapsed()
        ));
        histories.push(json!({"sid": sid, "events": target, "seq": seq, "turns": turns}));
    }
    let began = Instant::now();
    for index in 0..options.sessions.saturating_sub(histories.len()) {
        create_session(&mut client, &root)?;
        if index % 1000 == 999 {
            say(format_args!("sessions: {index} in {:?}", began.elapsed()));
        }
    }
    Ok(json!({"sessions": options.sessions, "histories": histories}))
}
