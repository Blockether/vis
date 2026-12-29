use super::*;
use std::io::Write as _;
use vis_codec::sse::{Decoder, Item};
use vis_contract::{
    content::{self, Block},
    event::{StepText, StepTextField, StepUpdated},
    open::or_default,
    sessions::ModelPref,
    steps::{Step, StepStatus},
};

/// The part of a turn that the command reads.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Turn {
    #[serde(deserialize_with = "or_default")]
    status: String,
    #[serde(deserialize_with = "or_default")]
    error: Option<Problem>,
    #[serde(deserialize_with = "content::stored")]
    content: Vec<Block>,
}

impl Turn {
    /// The turn has no final status.
    fn is_open(&self) -> bool {
        matches!(
            self.status.as_str(),
            "running" | "streaming" | "queued" | "pending"
        )
    }

    fn is_complete(&self) -> bool {
        matches!(self.status.as_str(), "completed" | "done")
    }

    fn error(&self) -> Option<String> {
        let error = self.error.as_ref()?;
        Some(format_error_text(error.message()))
    }

    /// The messages of the error blocks.
    fn block_errors(&self) -> Vec<&str> {
        let errors = self.content.iter().filter_map(|block| {
            if let Block::Error(error) = block {
                Some(error.message.as_str())
            } else {
                None
            }
        });
        errors.collect()
    }

    /// The Markdown of the answer.
    fn text(&self) -> String {
        let parts = self.content.iter().filter_map(|block| {
            if let Block::Prose { markdown, .. } | Block::Visual { markdown, .. } = block {
                Some(markdown.as_str())
            } else {
                None
            }
        });
        parts.collect::<Vec<_>>().join("\n\n")
    }
}

/// A turn, and the record of it that `--json` prints with all its fields.
struct Answer {
    record: serde_json::Map<String, Value>,
    turn: Turn,
}

impl Answer {
    fn new(record: serde_json::Map<String, Value>) -> io::Result<Self> {
        let turn = Turn::deserialize(&record).map_err(io::Error::other)?;
        Ok(Self { record, turn })
    }

    /// Add a field of this command to the record.
    fn note(&mut self, key: &str, value: impl Into<Value>) {
        self.record.insert(key.to_owned(), value.into());
    }

    fn json(mut self, sid: &str) -> String {
        self.note("session_id", sid);
        format!("{}\n", Value::Object(self.record))
    }
}

/// The checked options of one run, read before any gateway work.
struct Plan {
    schema: Option<Value>,
    toggles: Vec<(String, String)>,
}

pub(super) fn execute(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    if [
        "full-trace-json-stream",
        "full-trace-stream",
        "reasoning-effort",
    ]
    .iter()
    .any(|key| args.values.contains_key(key))
    {
        return Ok(Output::unimplemented());
    }
    // Check the schema and the toggles before any provider spend: a mistake is a usage error.
    let schema = match args.value("json-schema") {
        None => None,
        Some(value) => match structured::read_arg(value, env::var_os("HOME").map(PathBuf::from)) {
            Ok(arg) => Some(arg.schema),
            Err(error) => return Ok(schema_error(args.flag("json"), &error)),
        },
    };
    let plan = Plan {
        schema,
        toggles: toggle_pairs(args.value("toggles"))?,
    };
    if Endpoint::remote(globals)?.is_none()
        && let Some(refusal) = crate::config::refusal(
            &Options::new(globals, args)?.home,
            Some(&env::current_dir()?),
            vis_config::ConfigSources {
                global: !args.flag("no-global"),
                project: !args.flag("no-project"),
            },
        )
    {
        return Ok(refusal);
    }
    let mut endpoint = attached(globals, args)?;
    let client = endpoint.register()?;
    endpoint.lease = Some(client.clone());
    let result = execute_session(&endpoint, globals, args, &plan);
    endpoint.lease = None;
    endpoint.release(&client);
    result
}

/// The part of a session that the command reads.
#[derive(Deserialize)]
struct Session {
    #[serde(default)]
    id: String,
}

fn execute_session(
    endpoint: &Endpoint,
    globals: &Globals,
    args: &Arguments,
    plan: &Plan,
) -> io::Result<Output> {
    let existing = args.value("session-id");
    let session: Session = if let Some(id) = existing {
        if !is_uuid(id) {
            return Err(argument("Use a full session ID for this gateway."));
        }
        endpoint.get(&format!("/v1/sessions/{id}"))?
    } else {
        let values = |k| {
            args.value(k).map(|s| {
                s.split(',')
                    .map(str::trim)
                    .filter(|s| !s.is_empty())
                    .collect::<Vec<_>>()
            })
        };
        let sources = [
            (!args.flag("no-global")).then_some("global"),
            (!args.flag("no-project")).then_some("project"),
        ]
        .into_iter()
        .flatten()
        .collect::<Vec<_>>();
        let root = env::current_dir()?;
        let body = json!(NewSession {
            channel: Some("cli"),
            title: args.value("name"),
            root: &root.to_string_lossy(),
            runtime_id: globals.runtime.as_deref(),
            sources: Some(sources),
            extensions: values("extensions"),
        });
        endpoint.request_for(SLOW, Method::POST, "/v1/sessions", Some(body))?
    };
    let sid = Some(session.id.as_str())
        .filter(|id| is_uuid(id))
        .ok_or_else(|| argument("The gateway did not return a session ID."))?;
    let route = format!("/v1/sessions/{sid}");
    let chosen = choose_model(endpoint, &route, args, existing.is_some());
    let is_kept = existing.is_some() || args.flag("persist") && chosen.is_ok();
    let result = chosen.and_then(|before| {
        let mut output = with_toggles(endpoint, sid, &plan.toggles, existing.is_some(), || {
            let output = run(endpoint, sid, &route, args, plan.schema.as_ref())?;
            Ok(match args.value("trajectory") {
                Some(path) => trajectory(endpoint, &route, path, output),
                None => output,
            })
        });
        let restored = before.map_or(Ok(()), |before| {
            pin(endpoint, &route, &before)?.accepted().map(drop)
        });
        if let (Ok(output), Err(error)) = (&mut output, restored) {
            let lost = format!("The session did not get its model back: {error}\n");
            output.stderr.push_str(&lost);
        }
        output
    });
    if !is_kept {
        let _ = endpoint.request::<IgnoredAny>(Method::DELETE, &route, None);
    }
    result
}

fn run(
    endpoint: &Endpoint,
    sid: &str,
    route: &str,
    args: &Arguments,
    schema: Option<&Value>,
) -> io::Result<Output> {
    let prompt = args.value("prompt").unwrap_or_default();
    let is_json = args.flag("json");
    let Some(schema) = schema else {
        let is_plain = !is_json && !args.flag("code");
        let (answer, streamed) = turn(endpoint, sid, route, prompt, is_plain)?;
        return Ok(output(answer, sid, args, streamed));
    };
    let mut request = format!("{prompt}\n\n{}", structured::instruction(schema));
    let mut attempts = 1;
    let (mut answer, checked) = loop {
        let (answer, _) = turn(endpoint, sid, route, &request, false)?;
        let turn = &answer.turn;
        if turn.error.is_some() || !turn.is_complete() || !turn.block_errors().is_empty() {
            break (answer, None);
        }
        match structured::answer(schema, &turn.text()) {
            Err(errors) if attempts < structured::ATTEMPTS => {
                request = structured::correction(schema, &errors);
                attempts = attempts.saturating_add(1);
            }
            checked => break (answer, Some(checked)),
        }
    };
    let error = format!(
        "The answer does not match --json-schema after {attempts} {}.",
        if attempts == 1 { "attempt" } else { "attempts" }
    );
    match &checked {
        Some(Ok(document)) => answer.note("structured", document.clone()),
        Some(Err(_)) => {
            answer.note("error", error.as_str());
            answer.note("status", "error");
        }
        None => {}
    }
    answer.note("structured_attempts", attempts);
    if let Some(Err(errors)) = &checked
        && !errors.is_empty()
    {
        answer.note("schema_errors", json!(errors));
    }
    let is_valid = matches!(checked, Some(Ok(_)));
    Ok(match checked {
        _ if is_json => Output {
            code: u8::from(!is_valid),
            ..Output::stdout(answer.json(sid))
        },
        Some(Ok(document)) => Output::stdout(format!("{document}\n")),
        Some(Err(errors)) => {
            let mut lines = vec![format_error_text(&error)];
            lines.extend(errors.iter().map(|line| format!("  {line}")));
            failed(&lines)
        }
        None => failed(&failure(&answer.turn)),
    })
}

/// Without `--json`, stdout gets only the checked JSON document and errors go to stderr.
fn failed(lines: &[String]) -> Output {
    Output {
        stderr: format!("{}\n", lines.join("\n")),
        code: 1,
        ..Output::default()
    }
}

/// Why a turn gave no answer for `--json-schema`.
fn failure(turn: &Turn) -> Vec<String> {
    if let Some(error) = turn.error() {
        return vec![error];
    }
    let errors = turn.block_errors().into_iter();
    let errors: Vec<_> = errors
        .filter(|text| !text.trim().is_empty())
        .map(format_error_text)
        .collect();
    if !errors.is_empty() {
        return errors;
    }
    let text = turn.text();
    if !text.trim().is_empty() {
        return vec![text];
    }
    let status = if turn.status.is_empty() {
        "unknown"
    } else {
        &turn.status
    };
    vec![format!(
        "ERROR: the run ended with status {status} and no answer for --json-schema."
    )]
}

/// Set when the user stops the command (Ctrl-C, or the terminal closes). The
/// command then cancels its own turn, so that no turn stays without an owner.
fn interrupted() -> &'static std::sync::atomic::AtomicBool {
    use std::sync::{OnceLock, atomic::AtomicBool};
    static FLAG: OnceLock<&'static AtomicBool> = OnceLock::new();
    FLAG.get_or_init(|| {
        let flag: &'static AtomicBool = Box::leak(Box::new(AtomicBool::new(false)));
        let _ = thread::Builder::new()
            .name("vis-interrupt".into())
            .spawn(move || {
                let Ok(rt) = tokio::runtime::Builder::new_current_thread()
                    .enable_all()
                    .build()
                else {
                    return;
                };
                rt.block_on(stop_signal());
                flag.store(true, std::sync::atomic::Ordering::SeqCst);
            });
        flag
    })
}

#[cfg(unix)]
async fn stop_signal() {
    use tokio::signal::unix::{SignalKind, signal};
    let (Ok(mut term), Ok(mut hangup)) = (
        signal(SignalKind::terminate()),
        signal(SignalKind::hangup()),
    ) else {
        let _ = tokio::signal::ctrl_c().await;
        return;
    };
    tokio::select! {
        _ = tokio::signal::ctrl_c() => {}
        _ = term.recv() => {}
        _ = hangup.recv() => {}
    }
}

#[cfg(not(unix))]
async fn stop_signal() {
    let _ = tokio::signal::ctrl_c().await;
}

fn stopped() -> bool {
    interrupted().load(std::sync::atomic::Ordering::SeqCst)
}

const TICK: Duration = Duration::from_millis(250);

/// The answer text of a plain run, as its steps grow.
#[derive(Default)]
struct Prose {
    step: String,
    /// The text of the step.
    held: String,
    /// Its length in UTF-16 units. The offsets of the events count these.
    units: usize,
    /// Text went to stdout, so the final answer is not printed again.
    is_shown: bool,
}

impl Prose {
    /// A provider retry clears the text of the open step. A closed step adds none.
    fn restart(&mut self, step: &Step) {
        if step.status == StepStatus::Running
            && step.id.as_str() == self.step
            && step.assistant_prose.is_none()
        {
            self.step.clear();
        }
    }

    /// The text that a step event adds to stdout.
    fn next(&mut self, event: &StepText) -> Option<String> {
        if event.field != StepTextField::AssistantProse {
            return None;
        }
        let (step, text) = (event.step_id.as_str(), &event.text);
        let mut added = String::new();
        if self.step != step {
            self.step = step.to_owned();
            self.held.clear();
            self.units = 0;
            if self.is_shown {
                added.push_str("\n\n");
            }
        }
        let offset = usize::try_from(event.offset).ok()?;
        // Read back from the end: a piece keeps almost all of the text before it.
        let mut kept = self.held.len();
        for (index, old) in self.held.char_indices().rev() {
            if self.units <= offset {
                break;
            }
            self.units = self.units.saturating_sub(old.len_utf16());
            kept = index;
        }
        // An offset inside a pair of units keeps half of a character.
        let half = if self.units < offset && kept < self.held.len() {
            "\u{fffd}"
        } else {
            ""
        };
        let old = self.held.get(kept..)?;
        // Printed text cannot change: print only what follows it.
        let common = old
            .char_indices()
            .zip(half.chars().chain(text.chars()))
            .find(|((_, old), new)| old != new)
            .map_or(old.len(), |((index, _), _)| index);
        self.held.truncate(kept);
        self.held.extend([half, text]);
        self.units = [half, text]
            .into_iter()
            .flat_map(str::chars)
            .fold(self.units, |units, new| {
                units.saturating_add(new.len_utf16())
            });
        added.push_str(
            self.held
                .get(kept.saturating_add(common)..)
                .unwrap_or_default(),
        );
        self.is_shown |= !added.is_empty();
        Some(added).filter(|text| !text.is_empty())
    }
}

/// Read the event stream of the turn until its final event. `Ok(None)` when
/// the stream ends, fails or stays quiet first: the caller then reads the
/// turn record until it is final.
fn stream(
    endpoint: &Endpoint,
    events: &str,
    tid: &str,
    prose: &mut Option<Prose>,
) -> io::Result<Option<Answer>> {
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    rt.block_on(async {
        let Ok(Ok((response, driver))) = tokio::time::timeout(
            Duration::from_secs(10),
            endpoint.send(Method::GET, events, None, "text/event-stream"),
        )
        .await
        else {
            return Ok(None);
        };
        let result = async {
            if !response.status().is_success()
                || !response
                    .headers()
                    .get("content-type")
                    .and_then(|v| v.to_str().ok())
                    .is_some_and(|v| v.starts_with("text/event-stream"))
            {
                return Ok(None);
            }
            let mut body = response.into_body();
            let mut parser = Decoder::new(4 * 1024 * 1024);
            let mut quiet = Duration::ZERO;
            loop {
                if stopped() {
                    return Err(io::Error::from(io::ErrorKind::Interrupted));
                }
                let Ok(next) = tokio::time::timeout(TICK, body.frame()).await else {
                    quiet = quiet.saturating_add(TICK);
                    if quiet >= Duration::from_secs(90) {
                        return Ok(None);
                    }
                    continue;
                };
                quiet = Duration::ZERO;
                let Some(Ok(frame)) = next else {
                    return Ok(None);
                };
                let Ok(bytes) = frame.into_data() else {
                    continue;
                };
                let Ok(items) = parser.push(&bytes) else {
                    return Ok(None);
                };
                if let Some(end) = turn_events(items, tid, prose)? {
                    return Ok(Some(end));
                }
            }
        }
        .await;
        driver.abort();
        result
    })
}

/// The turn that an event belongs to.
#[derive(Deserialize)]
struct Subject {
    turn_id: String,
}

/// Show the text of a plain run, and give the final event of the turn `tid`.
fn turn_events(
    items: Vec<Item>,
    tid: &str,
    prose: &mut Option<Prose>,
) -> io::Result<Option<Answer>> {
    for item in items {
        let Item::Event(frame) = item else {
            continue;
        };
        let data = frame.data.as_str();
        if serde_json::from_str(data).map_or(true, |Subject { turn_id }| turn_id != tid) {
            continue;
        }
        match (frame.event.as_str(), prose.as_mut()) {
            ("turn.completed" | "turn.failed" | "turn.cancelled" | "turn.interrupted", _) => {
                return Answer::new(serde_json::from_str(data)?).map(Some);
            }
            ("step.updated", Some(prose)) => {
                if let Ok(StepUpdated { step, .. }) = serde_json::from_str(data) {
                    prose.restart(&step);
                }
            }
            ("step.text", Some(prose)) => {
                let event: Option<StepText> = serde_json::from_str(data).ok();
                if let Some(text) = event.and_then(|event| prose.next(&event)) {
                    let mut out = io::stdout().lock();
                    out.write_all(text.as_bytes())?;
                    out.flush()?;
                }
            }
            _ => {}
        }
    }
    Ok(None)
}

/// Read the turn record until it is final.
fn settle(endpoint: &Endpoint, path: &str) -> io::Result<Answer> {
    loop {
        let answer = Answer::new(endpoint.request_for(SLOW, Method::GET, path, None)?)?;
        if !answer.turn.is_open() {
            return Ok(answer);
        }
        let start = Instant::now();
        let until = Duration::from_millis(500);
        while start.elapsed() < until {
            if stopped() {
                return Err(io::Error::from(io::ErrorKind::Interrupted));
            }
            thread::sleep(Duration::from_millis(50));
        }
    }
}

/// The part of a new turn that the command reads.
#[derive(Deserialize)]
struct Submitted {
    #[serde(default)]
    turn_id: String,
    /// The events after this cursor belong to the turn.
    seq: Option<u64>,
}

/// The body of a new turn.
#[derive(Serialize)]
struct Ask<'a> {
    request: &'a str,
}

/// Run one turn and wait for its final record. Plain output streams the
/// Markdown answer to stdout. When the user stops the command, it cancels the turn.
fn turn(
    endpoint: &Endpoint,
    sid: &str,
    route: &str,
    request: &str,
    plain: bool,
) -> io::Result<(Answer, bool)> {
    interrupted();
    let body = Some(json!(Ask { request }));
    let submitted: Submitted =
        endpoint.request_for(SLOW, Method::POST, &format!("{route}/turns"), body)?;
    let cursor = submitted
        .seq
        .ok_or_else(|| argument("The gateway did not return a turn cursor."))?;
    let tid = Some(submitted.turn_id.as_str())
        .filter(|id| is_uuid(id))
        .ok_or_else(|| argument("The gateway did not return a turn ID."))?;
    let events = format!("/v1/events?sids={sid}:{cursor}&app_patches=elided&app_opens=summary");
    let record = format!("{route}/turns/{tid}");
    let mut prose = plain.then(Prose::default);
    let result = stream(endpoint, &events, tid, &mut prose).and_then(|terminal| match terminal {
        Some(terminal) if plain => Ok(terminal),
        _ => settle(endpoint, &record),
    });
    match result {
        Ok(answer) => Ok((answer, prose.is_some_and(|prose| prose.is_shown))),
        Err(error) if error.kind() == io::ErrorKind::Interrupted => {
            let path = format!("{record}/cancel");
            let _ = endpoint.request::<IgnoredAny>(Method::POST, &path, None);
            Err(argument("Stopped. The turn is cancelled."))
        }
        Err(error) => Err(error),
    }
}

fn output(answer: Answer, sid: &str, args: &Arguments, streamed: bool) -> Output {
    let turn = &answer.turn;
    let code = u8::from(!turn.is_complete());
    let stdout = if args.flag("json") {
        answer.json(sid)
    } else if args.flag("code") {
        return code_output(turn, code);
    } else if let Some(error) = turn.error() {
        format!("{error}\n")
    } else if streamed {
        "\n".into()
    } else {
        format!("{}\n", turn.text())
    };
    Output {
        stdout,
        code,
        ..Output::default()
    }
}

#[derive(Serialize)]
struct Refused<'a> {
    status: &'static str,
    error: &'a str,
    #[serde(skip_serializing_if = "<[_]>::is_empty")]
    schema_errors: &'a [String],
}

/// Report an unusable `--json-schema` value. With `--json`, the report is the envelope on stdout.
fn schema_error(json: bool, error: &structured::SchemaArgError) -> Output {
    if json {
        let envelope = json!(Refused {
            status: "error",
            error: &error.error,
            schema_errors: &error.schema_errors,
        });
        return Output {
            stdout: format!("{envelope}\n"),
            code: 2,
            ..Output::default()
        };
    }
    let mut stderr = format!("vis-agent: {}\n", error.error);
    for line in &error.schema_errors {
        stderr.push_str(&format!("  {line}\n"));
    }
    Output {
        stderr,
        code: 2,
        ..Output::default()
    }
}

/// `--toggles NAME=VALUE[,...]`. The gateway checks each name and value.
fn toggle_pairs(value: Option<&str>) -> io::Result<Vec<(String, String)>> {
    let mut pairs = Vec::new();
    for pair in value.unwrap_or_default().split(',') {
        if pair.trim().is_empty() {
            continue;
        }
        match pair.split_once('=') {
            Some((name, value)) if !value.trim().is_empty() => {
                pairs.push((name.to_owned(), value.to_owned()));
            }
            _ => return Err(argument(&format!("Toggle needs NAME=VALUE, got: {pair}"))),
        }
    }
    Ok(pairs)
}

/// The settings of a batch, by their ids.
#[derive(Deserialize)]
struct Settings {
    items: std::collections::BTreeMap<String, SettingItem>,
}

/// A setting, or why the gateway did not give it.
#[derive(Default, Deserialize)]
struct SettingItem {
    setting: Option<Setting>,
    status: Option<u16>,
    error: Option<Problem>,
}

/// The part of a setting that `--toggles` needs.
#[derive(Deserialize)]
struct Setting {
    #[serde(rename = "type")]
    kind: SettingKind,
    #[serde(default)]
    choices: Vec<String>,
    editor: Option<String>,
    source: Option<String>,
    #[serde(default)]
    value: Value,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum SettingKind {
    Enum,
    String,
    #[serde(other)]
    Switch,
}

/// The wire value of one `--toggles` pair for its setting, as the Vis CLI checks it.
fn toggle_value(name: &str, raw: &str, setting: &Setting) -> io::Result<Value> {
    match setting.kind {
        SettingKind::Enum => {
            let value = raw.strip_prefix(':').unwrap_or(raw);
            if setting.choices.iter().any(|choice| choice == value) {
                Ok(value.into())
            } else {
                Err(argument(&format!("Invalid value for {name}: {raw}")))
            }
        }
        SettingKind::String => {
            if setting.editor.as_deref() == Some("secret") {
                Err(argument(&format!(
                    "Secret setting {name} cannot be set on the command line. Use Settings."
                )))
            } else if raw.contains(['\n', '\r']) {
                Err(argument(&format!("Invalid value for {name}")))
            } else {
                Ok(raw.into())
            }
        }
        SettingKind::Switch => match raw.to_lowercase().as_str() {
            "true" | "on" | "yes" | "1" => Ok(true.into()),
            "false" | "off" | "no" | "0" => Ok(false.into()),
            _ => Err(argument(&format!(
                "Boolean toggle {name} needs true/false, got: {raw}"
            ))),
        },
    }
}

/// The body of a write to `/v1/settings`.
#[derive(Serialize)]
struct SettingWrite<'a> {
    scope: &'static str,
    target_id: &'a str,
    id: &'a str,
    action: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    value: Option<&'a Value>,
}

fn setting_write(
    endpoint: &Endpoint,
    sid: &str,
    id: &str,
    value: Option<&Value>,
) -> io::Result<()> {
    let body = json!(SettingWrite {
        scope: "session",
        target_id: sid,
        id,
        action: if value.is_some() { "value" } else { "inherit" },
        value,
    });
    endpoint
        .request::<IgnoredAny>(Method::POST, "/v1/settings", Some(body))
        .map(drop)
}

/// A session as `?include=model` shows it.
#[derive(Deserialize)]
struct Pinned {
    model_settings: ModelSettings,
}

#[derive(Deserialize)]
struct ModelSettings {
    model: Option<ModelPref>,
}

/// The model to pin. Without a model, the session has no pin.
#[derive(Default, Serialize)]
struct ModelWrite {
    #[serde(skip_serializing_if = "Option::is_none")]
    provider: Option<String>,
    model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    account: Option<String>,
}

impl ModelWrite {
    fn of(provider: Option<&str>, model: &str) -> Self {
        Self {
            provider: provider.map(str::to_owned),
            model: Some(model.to_owned()),
            account: None,
        }
    }
}

impl From<ModelPref> for ModelWrite {
    fn from(pin: ModelPref) -> Self {
        Self {
            provider: Some(pin.provider),
            model: Some(pin.model),
            account: pin.account,
        }
    }
}

/// The models of the gateway, in the order of each provider.
#[derive(Deserialize)]
struct Models {
    models: Vec<Listed>,
}

#[derive(Deserialize)]
struct Listed {
    provider: String,
    name: String,
}

/// Pin the model of `--provider` and `--model` for this run. Return the prior pin of a
/// saved session, which the caller puts back.
fn choose_model(
    endpoint: &Endpoint,
    route: &str,
    args: &Arguments,
    is_saved: bool,
) -> io::Result<Option<ModelWrite>> {
    let (provider, model) = (args.value("provider"), args.value("model"));
    if provider.is_none() && model.is_none() {
        return Ok(None);
    }
    let before = if is_saved {
        let session: Pinned = endpoint.get(&format!("{route}?include=model"))?;
        let pin = session.model_settings.model;
        Some(pin.map(ModelWrite::from).unwrap_or_default())
    } else {
        None
    };
    let reply = match (provider, model) {
        (Some(provider), None) => {
            let model = first_model(endpoint, provider)?;
            pin(endpoint, route, &ModelWrite::of(Some(provider), &model))?
        }
        (Some(provider), Some(model)) => {
            pin(endpoint, route, &ModelWrite::of(Some(provider), model))?
        }
        (None, Some(model)) => named(endpoint, route, model)?,
        (None, None) => return Ok(None),
    };
    reply.accepted()?;
    Ok(before)
}

/// Pin `provider/model`, or a model of the default provider. A model name can also have a
/// slash, and only the gateway knows its providers.
fn named(endpoint: &Endpoint, route: &str, name: &str) -> io::Result<Reply> {
    if let Some((provider, model)) = name.split_once('/') {
        let reply = pin(endpoint, route, &ModelWrite::of(Some(provider), model))?;
        let is_provider = reply
            .problem()
            .is_none_or(|problem| !problem.is("unknown-provider"));
        if is_provider {
            return Ok(reply);
        }
    }
    pin(endpoint, route, &ModelWrite::of(None, name))
}

fn first_model(endpoint: &Endpoint, provider: &str) -> io::Result<String> {
    let listed: Models = endpoint.request_for(SLOW, Method::GET, "/v1/models", None)?;
    let first = listed.models.into_iter().find(|m| m.provider == provider);
    first.map(|model| model.name).ok_or_else(|| {
        argument(&format!(
            "The gateway lists no model of the provider {provider}. Add --model."
        ))
    })
}

fn pin(endpoint: &Endpoint, route: &str, choice: &ModelWrite) -> io::Result<Reply> {
    let path = format!("{route}/model");
    let body = Bytes::from(vis_codec::json::to_vec(choice)?);
    let body = Some(("application/json", body));
    let media = "application/json";
    endpoint.exchange(Method::PATCH, &path, body, SLOW, ANSWER_LIMIT, media)
}

/// Set the toggles on the session for this run. A saved session gets its prior values back.
fn with_toggles(
    endpoint: &Endpoint,
    sid: &str,
    toggles: &[(String, String)],
    restore: bool,
    run: impl FnOnce() -> io::Result<Output>,
) -> io::Result<Output> {
    let mut previous: Vec<(String, Option<Value>)> = Vec::new();
    let applied = (|| {
        let names = toggles
            .iter()
            .map(|(name, _)| name)
            .collect::<std::collections::BTreeSet<_>>();
        let mut items = std::collections::BTreeMap::new();
        for names in names.into_iter().collect::<Vec<_>>().chunks(32) {
            let ids = names
                .iter()
                .map(|name| escaped(name))
                .collect::<Vec<_>>()
                .join(",");
            let path = format!("/v1/settings?scope=session&target_id={sid}&ids={ids}");
            items.append(&mut endpoint.get::<Settings>(&path)?.items);
        }
        for (name, raw) in toggles {
            let setting = match items.get(name) {
                Some(SettingItem {
                    status: Some(status),
                    error,
                    ..
                }) => return Err(item_error(name, *status, error.as_ref())),
                Some(SettingItem {
                    setting: Some(setting),
                    ..
                }) => setting,
                _ => return Err(argument("The gateway did not return a setting.")),
            };
            let value = toggle_value(name, raw, setting)?;
            let is_own = setting.source.as_deref() == Some("session");
            let prior = is_own.then(|| setting.value.clone());
            setting_write(endpoint, sid, name, Some(&value))?;
            previous.push((name.clone(), prior));
        }
        Ok(())
    })();
    let result = applied.and_then(|()| run());
    if restore {
        for (name, prior) in previous.iter().rev() {
            let _ = setting_write(endpoint, sid, name, prior.as_ref());
        }
    }
    result
}

/// The error of a failed item in a batch settings reply.
fn item_error(name: &str, status: u16, problem: Option<&Problem>) -> io::Error {
    match hyper::StatusCode::from_u16(status) {
        Ok(hyper::StatusCode::NOT_FOUND) => argument(&format!("Unknown toggle: {name}")),
        Ok(status) => http_error(status, problem),
        Err(error) => io::Error::other(error),
    }
}

/// Write the session trajectory (ATIF) to `path` as a private file.
fn trajectory(endpoint: &Endpoint, route: &str, path: &str, mut output: Output) -> Output {
    let written = (|| {
        let document: Value = endpoint.get(&format!("{route}/trajectory.json"))?;
        let path = match (path.strip_prefix("~/"), env::var_os("HOME")) {
            (Some(rest), Some(home)) => PathBuf::from(home).join(rest),
            _ => PathBuf::from(path),
        };
        let path = std::path::absolute(path)?;
        if let Some(dir) = path.parent() {
            fs::create_dir_all(dir)?;
        }
        discovery::write_atomic(&path, document.to_string().as_bytes())
    })();
    if let Err(error) = written {
        output.stderr.push_str(&format!(
            "vis-agent: cannot write the trajectory: {error}\n"
        ));
        output.code = output.code.max(1);
    }
    output
}

fn format_error_text(text: &str) -> String {
    if text.starts_with("ERROR:") {
        text.to_owned()
    } else {
        format!("ERROR: {text}")
    }
}

/// Print answer code blocks, not code that ran as a tool during the turn.
fn code_output(turn: &Turn, code: u8) -> Output {
    if let Some(error) = turn.error() {
        return failed(&[error]);
    }
    let blocks = turn.content.iter().filter_map(|block| {
        if let Block::Code(code) = block {
            Some(code.text.as_str())
        } else {
            None
        }
    });
    let blocks: Vec<_> = blocks.collect();
    if blocks.is_empty() {
        return Output {
            stderr: "Error: --code expects at least one code content block; got prose only.\n"
                .into(),
            code: 1,
            ..Output::default()
        };
    }
    Output {
        stdout: format!("{}\n", blocks.join("\n\n")),
        code,
        ..Output::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plain_output_streams_the_answer_text_of_each_step_once() {
        let mut prose = Prose::default();
        let mut out = String::new();
        let text = |prose: &mut Prose, step: &str, field, offset, text: &str| {
            let event = StepText::new(
                "t".into(),
                step.into(),
                1,
                2,
                field,
                offset,
                text.to_owned(),
            );
            prose.next(&event).unwrap_or_default()
        };
        let step = |id: &str, status| Step::new(id.into(), 1, 1, status, Vec::new());
        let answer = StepTextField::AssistantProse;
        out += &text(&mut prose, "t:1", StepTextField::Thinking, 0, "Hidden.");
        out += &text(&mut prose, "t:1", answer, 0, "I 🙂");
        out += &text(&mut prose, "t:1", answer, 4, " read. ");
        // The settled text has no blank end.
        out += &text(&mut prose, "t:1", answer, 9, ".");
        prose.restart(&step("t:1", StepStatus::Done));
        out += &text(&mut prose, "t:2", answer, 0, "Lost");
        // The provider sends the request again.
        prose.restart(&step("t:2", StepStatus::Running));
        out += &text(&mut prose, "t:2", answer, 0, "Done.");
        assert_eq!(out, "I 🙂 read. \n\nLost\n\nDone.");
        assert!(prose.is_shown);
    }

    #[test]
    fn a_piece_that_corrects_the_text_prints_what_follows_the_printed_part() {
        let mut prose = Prose::default();
        for (offset, text, printed) in [
            (0, "a\u{1f642}b", "a\u{1f642}b"),
            (3, "c", "c"),
            (1, "\u{1f642}cd", "d"),
            // Between the two units of a pair.
            (2, "x", "\u{fffd}x"),
            // After the end.
            (99, "!", "!"),
            (0, "a", ""),
            (1, "bc", "bc"),
        ] {
            let field = StepTextField::AssistantProse;
            let text = text.to_owned();
            let event = StepText::new("t".into(), "t:1".into(), 1, 2, field, offset, text);
            assert_eq!(prose.next(&event).unwrap_or_default(), printed, "{event:?}");
        }
    }

    /// The gateway test `a_call_has_the_settings_that_its_session_shows` sends the same write.
    #[test]
    fn a_toggle_is_a_setting_of_the_session_during_the_run() {
        use std::io::{Read as _, Write as _};
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let endpoint = Endpoint {
            authority: listener.local_addr().unwrap().to_string(),
            prefix: String::new(),
            token: None,
            local_pid: None,
            lifecycle_min: None,
            lease: None,
        };
        let row = json!({"type":"enum","choices":["quick","balanced","deep"],
            "source":"default","value":"balanced"});
        let page = json!({"items":{"reasoning_level":{"setting":row}}}).to_string();
        let server = std::thread::spawn(move || {
            let mut requests = Vec::new();
            for _ in 0..3 {
                let (mut stream, _) = listener.accept().unwrap();
                let mut request = Vec::new();
                let mut piece = [0; 4096];
                // The body of a write is one object, and a read has none.
                while !request.ends_with(b"}") && !request.ends_with(b"\r\n\r\n")
                    || request.starts_with(b"POST") && !request.ends_with(b"}")
                {
                    let count = stream.read(&mut piece).unwrap();
                    assert!(count > 0, "the request ended early");
                    request.extend_from_slice(&piece[..count]);
                }
                let head = "HTTP/1.1 200 OK\r\nContent-Type: application/json";
                let (count, page) = (page.len(), &page);
                write!(
                    stream,
                    "{head}\r\nContent-Length: {count}\r\nConnection: close\r\n\r\n{page}"
                )
                .unwrap();
                requests.push(String::from_utf8(request).unwrap());
            }
            requests
        });
        let toggles = toggle_pairs(Some("reasoning_level=deep")).unwrap();
        with_toggles(&endpoint, "one", &toggles, true, || Ok(Output::default())).unwrap();
        let requests = server.join().unwrap();
        let path = "/v1/settings?scope=session&target_id=one&ids=reasoning_level";
        assert!(requests[0].starts_with(&format!("GET {path} ")));
        let mut write = json!({"scope":"session","target_id":"one","id":"reasoning_level",
            "action":"value","value":"deep"});
        let body = |request: &str| -> Value {
            assert!(request.starts_with("POST /v1/settings "));
            serde_json::from_str(request.split_once("\r\n\r\n").unwrap().1).unwrap()
        };
        assert_eq!(body(&requests[1]), write);
        write["action"] = "inherit".into();
        write.as_object_mut().unwrap().remove("value");
        assert_eq!(body(&requests[2]), write);
    }

    /// A long answer comes in thousands of pieces. A piece reads no earlier text again.
    #[test]
    fn a_long_answer_takes_the_memory_of_its_text() {
        const PIECES: usize = 20_000;
        let piece = "word \u{1f642} ";
        let units = u64::try_from(piece.encode_utf16().count()).unwrap();
        let mut events: Vec<StepText> = (0..)
            .step_by(units.try_into().unwrap())
            .take(PIECES)
            .map(|offset| {
                let field = StepTextField::AssistantProse;
                StepText::new("t".into(), "t:1".into(), 1, 2, field, offset, piece.into())
            })
            .collect();
        // The settled text has no blank end.
        let last = events.last().unwrap();
        events.push(StepText {
            offset: last.offset + units - 1,
            text: "\n".into(),
            ..last.clone()
        });
        let mut prose = Prose::default();
        let mut shown = String::with_capacity(PIECES * piece.len() + 1);
        let (_, used) = vis_testkit::heap::used(|| {
            for event in &events {
                shown.extend(prose.next(event));
            }
        });
        assert_eq!(shown, piece.repeat(PIECES) + "\n");
        assert!(used.bytes < 6 * shown.len(), "{used:?}");
    }

    fn turn(record: &Value) -> Turn {
        Turn::deserialize(record).unwrap()
    }

    #[test]
    fn code_output_uses_answer_blocks_and_keeps_prose_off_stdout() {
        let blocks = turn(&json!({"content":[
            {"type":"prose","id":"a","markdown":"Explanation"},
            {"type":"code","id":"b","text":"first()"},
            {"type":"code","id":"c","text":"second()"}
        ]}));
        let output = code_output(&blocks, 0);
        assert_eq!(output.stdout, "first()\n\nsecond()\n");
        assert!(output.stderr.is_empty());
        assert_eq!(output.code, 0);

        let prose = turn(&json!({"content":[{"type":"prose","id":"a","markdown":"No code"}]}));
        let prose = code_output(&prose, 0);
        assert!(prose.stdout.is_empty());
        assert_eq!(
            prose.stderr,
            "Error: --code expects at least one code content block; got prose only.\n"
        );
        assert_eq!(prose.code, 1);

        let error = code_output(&turn(&json!({"error":"Provider stopped."})), 1);
        assert!(error.stdout.is_empty());
        assert_eq!(error.stderr, "ERROR: Provider stopped.\n");
        assert_eq!(error.code, 1);
        let error = turn(&json!({"error":{"message":"ERROR: Stopped."}})).error();
        assert_eq!(error.as_deref(), Some("ERROR: Stopped."));
    }

    #[test]
    fn json_output_keeps_the_fields_that_the_command_does_not_know() {
        let record = json!({"status":"completed","later":[1],"content":[{"type":"later"}]});
        let Value::Object(record) = record else {
            unreachable!()
        };
        let answer = Answer::new(record).unwrap();
        assert!(answer.turn.is_complete() && answer.turn.content.is_empty());
        assert_eq!(
            answer.json("s"),
            "{\"status\":\"completed\",\"later\":[1],\"content\":[{\"type\":\"later\"}],\"session_id\":\"s\"}\n"
        );
    }
}
