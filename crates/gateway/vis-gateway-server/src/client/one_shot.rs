use super::*;
use std::{collections::BTreeMap, io::Write as _};
use vis_codec::sse::{Decoder, Item};
use vis_contract::{
    content::Block,
    env::home,
    event::{Kind, StepText, StepTextField, StepUpdated, TurnEnded},
    nullable::Nullable,
    provider::ModelsCatalog,
    sessions::{ModelPref, SessionCreated, SessionModel},
    settings::{
        Setting, SettingAction, SettingEditor, SettingRefused, SettingScope, SettingSource,
        SettingType, SettingWrite, SettingsItem, SettingsItems,
    },
    steps::{Step, StepStatus},
    turns::{Turn, TurnSettledStatus, TurnStatus},
};

/// How a turn ended: the parts that the command shows.
#[derive(Clone, Copy)]
struct End<'a> {
    is_complete: bool,
    error: Option<&'a str>,
    content: &'a [Block],
}

impl<'a> From<&'a Turn> for End<'a> {
    fn from(turn: &'a Turn) -> Self {
        Self {
            is_complete: turn.status == TurnStatus::Completed,
            error: turn.error.as_deref(),
            content: turn.content.as_deref().unwrap_or_default(),
        }
    }
}

impl<'a> From<&'a TurnEnded> for End<'a> {
    fn from(turn: &'a TurnEnded) -> Self {
        Self {
            is_complete: turn.status == TurnSettledStatus::Completed,
            error: turn.error.as_deref(),
            content: turn.content.as_deref().unwrap_or_default(),
        }
    }
}

impl<'a> End<'a> {
    fn error(self) -> Option<String> {
        self.error.map(format_error_text)
    }

    /// The messages of the error blocks.
    fn block_errors(self) -> impl Iterator<Item = &'a str> {
        self.content.iter().filter_map(|block| {
            if let Block::Error(error) = block {
                Some(error.message.as_str())
            } else {
                None
            }
        })
    }

    /// The Markdown of the answer.
    fn text(self) -> String {
        let parts = self.content.iter().filter_map(|block| {
            if let Block::Prose { markdown, .. } | Block::Visual { markdown, .. } = block {
                Some(markdown.as_str())
            } else {
                None
            }
        });
        parts.collect::<Vec<_>>().join("\n\n")
    }

    /// The end as people read it.
    fn output(self, is_streamed: bool) -> Output {
        let stdout = if let Some(error) = self.error() {
            format!("{error}\n")
        } else if is_streamed {
            "\n".into()
        } else {
            format!("{}\n", self.text())
        };
        Output {
            stdout,
            code: u8::from(!self.is_complete),
            ..Output::default()
        }
    }
}

/// What `--json` prints: the record of the turn, and what `--json-schema` adds to it.
#[derive(Serialize)]
struct Report<'a> {
    #[serde(flatten)]
    turn: &'a Turn,
    /// The answer that matches the schema.
    #[serde(skip_serializing_if = "Option::is_none")]
    structured: Option<&'a Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    structured_attempts: Option<u32>,
    #[serde(skip_serializing_if = "<[_]>::is_empty")]
    schema_errors: &'a [String],
}

impl<'a> Report<'a> {
    const fn new(turn: &'a Turn) -> Self {
        Self {
            turn,
            structured: None,
            structured_attempts: None,
            schema_errors: &[],
        }
    }

    fn output(&self, is_valid: bool) -> Output {
        Output {
            code: u8::from(!is_valid),
            ..Output::stdout(format!("{}\n", crate::json_text(self)))
        }
    }
}

/// The checked options of one run, read before any gateway work.
struct Plan {
    schema: Option<Value>,
    toggles: Vec<(String, String)>,
}

pub(super) fn execute(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    if [
        Name::FullTraceJsonStream,
        Name::FullTraceStream,
        Name::ReasoningEffort,
    ]
    .iter()
    .any(|name| args.flag(*name))
    {
        return Ok(Output::unimplemented());
    }
    // Check the schema and the toggles before any provider spend: a mistake is a usage error.
    let schema = match args.value(Name::JsonSchema) {
        None => None,
        Some(value) => match structured::read_arg(value, home()) {
            Ok(arg) => Some(arg.schema),
            Err(error) => return Ok(schema_error(args.flag(Name::Json), &error)),
        },
    };
    let plan = Plan {
        schema,
        toggles: toggle_pairs(args.value(Name::Toggles))?,
    };
    let local = Endpoint::local(globals, args)?;
    if local.is_none()
        && Endpoint::remote(globals)?.is_none()
        && let Some(refusal) = crate::config::refusal(
            &Options::new(globals, args)?.home,
            Some(&env::current_dir()?),
            vis_config::ConfigSources {
                global: !args.flag(Name::NoGlobal),
                project: !args.flag(Name::NoProject),
            },
        )
    {
        return Ok(refusal);
    }
    if let Some(endpoint) = local {
        return execute_session(&endpoint, globals, args, &plan);
    }
    let mut endpoint = legacy_attached(globals, args)?;
    let client = endpoint.register()?;
    endpoint.lease = Some(client.clone());
    let result = execute_session(&endpoint, globals, args, &plan);
    endpoint.lease = None;
    endpoint.release(&client);
    result
}

fn execute_session(
    endpoint: &Endpoint,
    globals: &Globals,
    args: &Arguments,
    plan: &Plan,
) -> io::Result<Output> {
    let existing = args.value(Name::SessionId);
    let created;
    let sid = if let Some(id) = existing {
        if !is_uuid(id) {
            return Err(argument("Use a full session ID for this gateway."));
        }
        let IgnoredAny = endpoint.get(&format!("/v1/sessions/{id}"))?;
        id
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
            (!args.flag(Name::NoGlobal)).then_some(Source::Global),
            (!args.flag(Name::NoProject)).then_some(Source::Project),
        ]
        .into_iter()
        .flatten()
        .collect::<Vec<_>>();
        let root = env::current_dir()?;
        let body = wire(&NewSession {
            channel: Some("cli"),
            title: args.value(Name::Name),
            root: &root.to_string_lossy(),
            runtime_id: globals.runtime.as_deref(),
            sources: Some(sources),
            extensions: values(Name::Extensions),
        });
        let session: SessionCreated =
            endpoint.request_for(SLOW, Method::POST, "/v1/sessions", Some(body))?;
        created = session.id;
        &created
    };
    let route = format!("/v1/sessions/{sid}");
    let chosen = choose_model(endpoint, &route, args, existing.is_some());
    let is_kept = existing.is_some() || args.flag(Name::Persist) && chosen.is_ok();
    let result = chosen.and_then(|before| {
        let mut output = with_toggles(endpoint, sid, &plan.toggles, existing.is_some(), || {
            let output = run(endpoint, sid, &route, args, plan.schema.as_ref())?;
            Ok(match args.value(Name::Trajectory) {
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
    let prompt = args.value(Name::Prompt).unwrap_or_default();
    let is_json = args.flag(Name::Json);
    let start = |request: &str| Running::start(endpoint, sid, route, request);
    let Some(schema) = schema else {
        if !is_json && !args.flag(Name::Code) {
            return start(prompt)?.shown();
        }
        let turn = start(prompt)?.recorded()?;
        return Ok(if is_json {
            Report::new(&turn).output(turn.status == TurnStatus::Completed)
        } else {
            code_output(End::from(&turn))
        });
    };
    let mut request = format!("{prompt}\n\n{}", structured::instruction(schema));
    let mut attempts = 1;
    let (mut turn, checked) = loop {
        let turn = start(&request)?.recorded()?;
        let end = End::from(&turn);
        if end.error.is_some() || !end.is_complete || end.block_errors().next().is_some() {
            break (turn, None);
        }
        match structured::answer(schema, &end.text()) {
            Err(errors) if attempts < structured::ATTEMPTS => {
                request = structured::correction(schema, &errors);
                attempts = attempts.saturating_add(1);
            }
            checked => break (turn, Some(checked)),
        }
    };
    let error = format!(
        "The answer does not match --json-schema after {attempts} {}.",
        if attempts == 1 { "attempt" } else { "attempts" }
    );
    if is_json {
        if let Some(Err(_)) = &checked {
            turn.status = TurnStatus::Failed;
            turn.error = Some(error);
        }
        let report = Report {
            structured: checked.as_ref().and_then(|checked| checked.as_ref().ok()),
            structured_attempts: Some(attempts),
            schema_errors: match &checked {
                Some(Err(errors)) => errors,
                _ => &[],
            },
            ..Report::new(&turn)
        };
        return Ok(report.output(report.structured.is_some()));
    }
    Ok(match checked {
        Some(Ok(document)) => Output::stdout(format!("{document}\n")),
        Some(Err(errors)) => {
            let mut lines = vec![format_error_text(&error)];
            lines.extend(errors.iter().map(|line| format!("  {line}")));
            failed(&lines)
        }
        None => failed(&failure(&turn)),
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
    let end = End::from(turn);
    if let Some(error) = end.error() {
        return vec![error];
    }
    let errors: Vec<_> = end
        .block_errors()
        .filter(|text| !text.trim().is_empty())
        .map(format_error_text)
        .collect();
    if !errors.is_empty() {
        return errors;
    }
    let text = end.text();
    if !text.trim().is_empty() {
        return vec![text];
    }
    vec![format!(
        "ERROR: the run ended with status {} and no answer for --json-schema.",
        turn.status.wire()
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
) -> io::Result<Option<TurnEnded>> {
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
                    .get(Header::ContentType.name())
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

/// Show the text of a plain run, and give the final event of the turn `tid`.
fn turn_events(
    items: Vec<Item>,
    tid: &str,
    prose: &mut Option<Prose>,
) -> io::Result<Option<TurnEnded>> {
    for item in items {
        let Item::Event(frame) = item else {
            continue;
        };
        let data = frame.data.as_bytes();
        match (Kind::from_wire(&frame.event), prose.as_mut()) {
            (
                Some(
                    Kind::TurnCompleted
                    | Kind::TurnFailed
                    | Kind::TurnCancelled
                    | Kind::TurnInterrupted,
                ),
                _,
            ) => {
                let end: TurnEnded = read(data)?;
                if end.turn_id.as_str() == tid {
                    return Ok(Some(end));
                }
            }
            (Some(Kind::StepUpdated), Some(prose)) => {
                let StepUpdated { turn_id, step, .. } = read(data)?;
                if turn_id.as_str() == tid {
                    prose.restart(&step);
                }
            }
            (Some(Kind::StepText), Some(prose)) => {
                let event: StepText = read(data)?;
                if event.turn_id.as_str() == tid
                    && let Some(text) = prose.next(&event)
                {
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

/// The body of a new turn.
#[derive(Serialize)]
struct Ask<'a> {
    request: &'a str,
}

/// A turn of this command. When the user stops the command, it cancels the turn.
struct Running<'a> {
    endpoint: &'a Endpoint,
    tid: String,
    /// The path of the turn.
    path: String,
    /// The path of the events after the start of the turn.
    events: String,
}

impl<'a> Running<'a> {
    fn start(endpoint: &'a Endpoint, sid: &str, route: &str, request: &str) -> io::Result<Self> {
        interrupted();
        let turns = format!("{route}/turns");
        let body = Some(wire(&Ask { request }));
        let turn: Turn = endpoint.request_for(SLOW, Method::POST, &turns, body)?;
        let cursor = turn
            .seq
            .ok_or_else(|| argument("The gateway did not return a turn cursor."))?;
        let tid = turn.turn_id.to_string();
        Ok(Self {
            endpoint,
            path: format!("{turns}/{tid}"),
            events: format!("/v1/events?sids={sid}:{cursor}&app_patches=elided&app_opens=summary"),
            tid,
        })
    }

    /// Stream the Markdown answer to stdout, and show how the turn ended.
    fn shown(&self) -> io::Result<Output> {
        let mut prose = Some(Prose::default());
        self.or_cancel(|| {
            let ended = stream(self.endpoint, &self.events, &self.tid, &mut prose)?;
            let is_streamed = prose.as_ref().is_some_and(|prose| prose.is_shown);
            Ok(match &ended {
                Some(ended) => End::from(ended).output(is_streamed),
                None => End::from(&self.settled()?).output(is_streamed),
            })
        })
    }

    /// Wait for the end of the turn and read its record.
    fn recorded(&self) -> io::Result<Turn> {
        self.or_cancel(|| {
            stream(self.endpoint, &self.events, &self.tid, &mut None)?;
            self.settled()
        })
    }

    /// Read the turn record until it is final.
    fn settled(&self) -> io::Result<Turn> {
        loop {
            let turn: Turn = self
                .endpoint
                .request_for(SLOW, Method::GET, &self.path, None)?;
            if !matches!(turn.status, TurnStatus::Queued | TurnStatus::Streaming) {
                return Ok(turn);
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

    fn or_cancel<T>(&self, wait: impl FnOnce() -> io::Result<T>) -> io::Result<T> {
        wait().map_err(|error| {
            if error.kind() != io::ErrorKind::Interrupted {
                return error;
            }
            let path = format!("{}/cancel", self.path);
            let _ = self
                .endpoint
                .request::<IgnoredAny>(Method::POST, &path, None);
            argument("Stopped. The turn is cancelled.")
        })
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
        let envelope = crate::json_text(&Refused {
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

/// The wire value of one `--toggles` pair for its setting, as the Vis CLI checks it.
fn toggle_value(name: &str, raw: &str, setting: &Setting) -> io::Result<Value> {
    match setting.r#type {
        SettingType::Enum => {
            let value = raw.strip_prefix(':').unwrap_or(raw);
            if setting
                .choices
                .iter()
                .flatten()
                .any(|choice| choice == value)
            {
                Ok(value.into())
            } else {
                Err(argument(&format!("Invalid value for {name}: {raw}")))
            }
        }
        SettingType::String => {
            if setting.editor == Some(SettingEditor::Secret) {
                Err(argument(&format!(
                    "Secret setting {name} cannot be set on the command line. Use Settings."
                )))
            } else if raw.contains(['\n', '\r']) {
                Err(argument(&format!("Invalid value for {name}")))
            } else {
                Ok(raw.into())
            }
        }
        SettingType::Boolean | SettingType::Number | SettingType::Array | SettingType::Object => {
            match raw.to_lowercase().as_str() {
                "true" | "on" | "yes" | "1" => Ok(true.into()),
                "false" | "off" | "no" | "0" => Ok(false.into()),
                _ => Err(argument(&format!(
                    "Boolean toggle {name} needs true/false, got: {raw}"
                ))),
            }
        }
    }
}

fn setting_write(endpoint: &Endpoint, sid: &str, id: &str, value: Option<Value>) -> io::Result<()> {
    let (action, value) = match value {
        None => (SettingAction::Inherit, Nullable::Absent),
        Some(Value::Null) => (SettingAction::Value, Nullable::Null),
        Some(value) => (SettingAction::Value, Nullable::Value(value)),
    };
    let body = wire(&SettingWrite {
        scope: Some(SettingScope::Session),
        target_id: Some(sid.to_owned()),
        id: id.to_owned(),
        action,
        value,
        is_locked: None,
    });
    endpoint
        .request::<IgnoredAny>(Method::POST, "/v1/settings", Some(body))
        .map(drop)
}

/// A session as `?include=model` shows it.
#[derive(Deserialize)]
struct Pinned {
    model_settings: SessionModel,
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

/// Pin the model of `--provider` and `--model` for this run. Return the prior pin of a
/// saved session, which the caller puts back.
fn choose_model(
    endpoint: &Endpoint,
    route: &str,
    args: &Arguments,
    is_saved: bool,
) -> io::Result<Option<ModelWrite>> {
    let (provider, model) = (args.value(Name::Provider), args.value(Name::Model));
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
            .is_none_or(|problem| problem.kind != "unknown-provider");
        if is_provider {
            return Ok(reply);
        }
    }
    pin(endpoint, route, &ModelWrite::of(None, name))
}

fn first_model(endpoint: &Endpoint, provider: &str) -> io::Result<String> {
    let listed: ModelsCatalog = endpoint.request_for(SLOW, Method::GET, "/v1/models", None)?;
    let first = listed.models.into_iter().find(|m| m.provider == provider);
    first.map(|model| model.name).ok_or_else(|| {
        argument(&format!(
            "The gateway lists no model of the provider {provider}. Add --model."
        ))
    })
}

fn pin(endpoint: &Endpoint, route: &str, choice: &ModelWrite) -> io::Result<Reply> {
    let path = format!("{route}/model");
    let body = Some(("application/json", wire(choice)));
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
        let mut items = BTreeMap::new();
        for names in names.into_iter().collect::<Vec<_>>().chunks(32) {
            let ids = names
                .iter()
                .map(|name| escaped(name))
                .collect::<Vec<_>>()
                .join(",");
            let path = format!("/v1/settings?scope=session&target_id={sid}&ids={ids}");
            items.append(&mut endpoint.get::<SettingsItems>(&path)?.items);
        }
        for (name, raw) in toggles {
            let setting = match items.get(name) {
                Some(SettingsItem::SettingRefused(refused)) => {
                    return Err(item_error(name, refused));
                }
                Some(SettingsItem::SettingFound(found)) => &found.setting,
                None => return Err(argument("The gateway did not return a setting.")),
            };
            let value = toggle_value(name, raw, setting)?;
            let is_own = setting.source == Some(SettingSource::Session);
            let prior = is_own.then(|| setting.value.value().cloned().unwrap_or_default());
            setting_write(endpoint, sid, name, Some(value))?;
            previous.push((name.clone(), prior));
        }
        Ok(())
    })();
    let result = applied.and_then(|()| run());
    if restore {
        for (name, prior) in previous.into_iter().rev() {
            let _ = setting_write(endpoint, sid, &name, prior);
        }
    }
    result
}

/// The error of a failed item in a batch settings reply.
fn item_error(name: &str, item: &SettingRefused) -> io::Error {
    let Ok(status) = u16::try_from(item.status) else {
        return io::Error::other("Invalid gateway HTTP status");
    };
    match hyper::StatusCode::from_u16(status) {
        Ok(hyper::StatusCode::NOT_FOUND) => argument(&format!("Unknown toggle: {name}")),
        Ok(status) => http_error(status, Some(&item.error.message)),
        Err(error) => io::Error::other(error),
    }
}

/// Write the session trajectory (ATIF) to `path` as a private file.
fn trajectory(endpoint: &Endpoint, route: &str, path: &str, mut output: Output) -> Output {
    let written = (|| {
        let from = format!("{route}/trajectory.json");
        let document = endpoint.raw_request(Method::GET, &from, None, QUICK, ANSWER_LIMIT)?;
        let IgnoredAny = read(&document)?;
        let path = match (path.strip_prefix("~/"), home()) {
            (Some(rest), Some(home)) => home.join(rest),
            _ => PathBuf::from(path),
        };
        let path = std::path::absolute(path)?;
        if let Some(dir) = path.parent() {
            fs::create_dir_all(dir)?;
        }
        discovery::write_atomic(&path, &document)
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
fn code_output(end: End<'_>) -> Output {
    if let Some(error) = end.error() {
        return failed(&[error]);
    }
    let blocks = end.content.iter().filter_map(|block| {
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
        code: u8::from(!end.is_complete),
        ..Output::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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

    #[test]
    fn settings_batch_rejects_an_incomplete_error_item() {
        for page in [
            r#"{"items":{"reasoning_level":{"status":404}}}"#,
            r#"{"items":{"reasoning_level":{"status":404,"error":{"type":"unknown-setting"}}}}"#,
        ] {
            assert!(read::<SettingsItems>(page.as_bytes()).is_err(), "{page}");
        }
    }

    /// The gateway test `a_call_has_the_settings_that_its_session_shows` sends the same write.
    #[test]
    fn a_toggle_is_a_setting_of_the_session_during_the_run() {
        use std::io::{Read as _, Write as _};
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let endpoint = Endpoint {
            transport: Transport::Tcp,
            authority: listener.local_addr().unwrap().to_string(),
            prefix: String::new(),
            token: None,
            local_pid: None,
            lifecycle_min: None,
            lease: None,
        };
        let row = json!({"id":"reasoning_level","label":"Reasoning","type":"enum",
            "choices":["quick","balanced","deep"],"source":"default","value":"balanced"});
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

    fn turn(fields: Value) -> Turn {
        let mut turn = json!({"turn_id":"t","session_id":"s","status":"completed",
            "request_kind":"user","created_at":1});
        for (name, value) in fields.as_object().unwrap() {
            turn[name] = value.clone();
        }
        Turn::deserialize(turn).unwrap()
    }

    #[test]
    fn code_output_uses_answer_blocks_and_keeps_prose_off_stdout() {
        let blocks = turn(json!({"content":[
            {"type":"prose","id":"a","markdown":"Explanation"},
            {"type":"code","id":"b","text":"first()"},
            {"type":"code","id":"c","text":"second()"}
        ]}));
        let output = code_output(End::from(&blocks));
        assert_eq!(output.stdout, "first()\n\nsecond()\n");
        assert!(output.stderr.is_empty());
        assert_eq!(output.code, 0);

        let prose = turn(json!({"content":[{"type":"prose","id":"a","markdown":"No code"}]}));
        let prose = code_output(End::from(&prose));
        assert!(prose.stdout.is_empty());
        assert_eq!(
            prose.stderr,
            "Error: --code expects at least one code content block; got prose only.\n"
        );
        assert_eq!(prose.code, 1);

        for text in ["Provider stopped.", "ERROR: Provider stopped."] {
            let failed = turn(json!({"status":"failed","error":text}));
            let error = code_output(End::from(&failed));
            assert!(error.stdout.is_empty());
            assert_eq!(error.stderr, "ERROR: Provider stopped.\n");
            assert_eq!(error.code, 1);
        }
    }

    #[test]
    fn json_output_is_the_record_of_the_turn_with_the_checked_answer() {
        let turn = turn(json!({"content":[]}));
        let document = json!({"n":1});
        let report = Report {
            structured: Some(&document),
            structured_attempts: Some(2),
            ..Report::new(&turn)
        };
        let mut expected = json!(turn);
        let printed = |report: &Report<'_>| -> Value {
            let output = report.output(true);
            assert_eq!(output.code, 0);
            serde_json::from_str(&output.stdout).unwrap()
        };
        assert_eq!(expected["session_id"], "s");
        assert_eq!(printed(&Report::new(&turn)), expected);
        expected["structured"] = document.clone();
        expected["structured_attempts"] = 2.into();
        assert_eq!(printed(&report), expected);
    }
}
