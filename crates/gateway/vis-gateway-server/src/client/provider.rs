//! The `providers` commands. The gateway can be newer than this client: a word that the contract of
//! this build does not have reads as absent, and a word that is only shown stays text.

use super::*;
use serde::Serialize;
#[cfg(unix)]
use std::io::Write as _;
use std::{
    collections::BTreeMap,
    fmt::Write as _,
    io::{BufRead, IsTerminal, Read as _},
};
use vis_contract::{
    open::or_default,
    provider::{
        AuthState, CallbackMode, RateLimits, SignInFlowFields, SignInKind, SignInPurpose,
        SignInStatus,
    },
};

/// The part of a provider or of a preset that the commands show.
#[derive(Deserialize)]
struct Named {
    id: String,
    label: Option<String>,
    base_url: Option<String>,
}

#[derive(Deserialize)]
struct Catalog {
    providers: Vec<Named>,
}

#[derive(Deserialize)]
struct Presets {
    presets: Vec<Named>,
}

/// The part of a provider status that has a place of its own in the output.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Status {
    #[serde(deserialize_with = "or_default")]
    auth_state: Option<AuthState>,
    #[serde(deserialize_with = "or_default")]
    is_authenticated: bool,
    #[serde(deserialize_with = "or_default")]
    error: Option<String>,
}

/// The status with all its fields: each provider has others.
#[derive(Deserialize)]
struct StatusAnswer {
    status: serde_json::Map<String, Value>,
}

/// What `--json` prints for a provider that the gateway does not know.
#[derive(Serialize)]
struct Unknown<'a> {
    provider: &'a str,
    error: &'static str,
}

/// What `--json` prints for one provider. It has no credentials.
#[derive(Serialize)]
struct Record {
    provider: String,
    label: String,
    state: AuthState,
    authenticated: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<String>,
}

impl Record {
    fn new(id: &str, label: &str, status: Status) -> Self {
        let state = status.auth_state.unwrap_or(AuthState::Unverified);
        Self {
            provider: id.to_owned(),
            label: label.to_owned(),
            state,
            authenticated: state == AuthState::Verified
                || (state != AuthState::Rejected && status.is_authenticated),
            error: status.error,
        }
    }

    /// The `Authenticated:` text.
    const fn summary(&self) -> &'static str {
        match self.state {
            AuthState::Verified => "verified",
            AuthState::Rejected => "rejected",
            AuthState::Degraded => "usable; live check unavailable",
            AuthState::Unverified if self.authenticated => "saved, not verified",
            AuthState::Unverified => "not verified",
            AuthState::SignedOut => "not signed in",
        }
    }

    /// The exit code of `providers status ID`: 0 verified, 4 signed in but not verified,
    /// 3 not signed in.
    const fn code(&self) -> u8 {
        match self.state {
            AuthState::Verified => 0,
            _ if self.authenticated => 4,
            _ => 3,
        }
    }
}

#[derive(Deserialize)]
struct ReportAnswer {
    report: Report,
}

/// The part of a limit report that the commands show.
#[derive(Default, Deserialize)]
struct Report {
    status: String,
    #[serde(default, rename = "static")]
    catalog: RateLimits,
    #[serde(default)]
    dynamic: Quotas,
    error: Option<Problem>,
}

#[derive(Default, Deserialize)]
struct Quotas {
    limits: Vec<Quota>,
    note: Option<String>,
}

/// One quota of an account.
#[derive(Deserialize)]
struct Quota {
    #[serde(default)]
    label: String,
    scope: Option<String>,
    kind: Option<String>,
    window: Option<Window>,
    #[serde(default)]
    is_unlimited: bool,
    #[serde(default, deserialize_with = "or_default")]
    used: Option<f64>,
    #[serde(default, deserialize_with = "or_default")]
    limit: Option<f64>,
    #[serde(default, deserialize_with = "or_default")]
    remaining: Option<f64>,
    note: Option<String>,
}

#[derive(Deserialize)]
struct Window {
    kind: Option<String>,
    unit: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    size: Option<i64>,
    #[serde(default, deserialize_with = "or_default")]
    resets_at: Option<i64>,
}

/// The part of a sign-in flow that the command reads.
#[derive(Deserialize)]
struct Flow {
    flow_id: String,
    #[serde(default, deserialize_with = "or_default")]
    kind: Option<SignInKind>,
    url: Option<String>,
    user_code: Option<String>,
    interval_ms: Option<u64>,
    #[serde(default, deserialize_with = "or_default")]
    callback_mode: Option<CallbackMode>,
    #[serde(default, deserialize_with = "or_default")]
    purpose: Option<SignInPurpose>,
    /// More inputs of an API key flow, such as an optional AccessKey pair.
    #[serde(default)]
    fields: Vec<SignInFlowFields>,
}

/// How a sign-in step ended.
#[derive(Deserialize)]
struct Verdict {
    #[serde(default, deserialize_with = "or_default")]
    status: Option<SignInStatus>,
}

/// `Available providers:` and one `id  label` line for each provider, as Vis prints them.
fn available(known: &BTreeMap<&str, (&str, Option<&str>)>) -> String {
    if known.is_empty() {
        return "No providers registered.\n".into();
    }
    let width = known
        .keys()
        .map(|id| id.chars().count())
        .max()
        .unwrap_or(0)
        .saturating_add(2);
    let mut out = String::from("Available providers:\n");
    for (id, (label, _)) in known {
        let _ = writeln!(out, "  {id:<width$}{label}");
    }
    out
}

const RULE: &str = "  ─────────────────────────────────\n";

pub(super) fn execute(globals: &Globals, op: &str, args: &Arguments) -> io::Result<Output> {
    let endpoint = attached(globals, args)?;
    let selected = args.value("provider");
    let Catalog { providers } = endpoint.get("/v1/models")?;
    let Presets { presets } = endpoint.get("/v1/provider-presets")?;
    let known: BTreeMap<_, _> = providers
        .iter()
        .map(|row| {
            let id = row.id.as_str();
            let preset = presets.iter().find(|preset| preset.id == id);
            let label = row.label.as_deref();
            let label = label.or_else(|| preset?.label.as_deref()).unwrap_or(id);
            let base = row.base_url.as_deref();
            (id, (label, base.or_else(|| preset?.base_url.as_deref())))
        })
        .collect();
    let quiet = args.flag("quiet");
    let json_out = args.flag("json");
    if selected.is_none() && matches!(op, "auth" | "logout") {
        return Ok(Output::stdout(format!(
            "Usage: vis-agent providers {op} <provider>\n\n{}",
            available(&known)
        )));
    }
    if let Some(id) = selected
        && !known.contains_key(id)
    {
        if op == "limits" && presets.iter().any(|preset| preset.id == id) {
            let mut out = String::new();
            limits(&endpoint, id, id, &mut out);
            return Ok(Output::stdout(out));
        }
        let out = if quiet {
            String::new()
        } else if json_out {
            format!(
                "{}\n",
                json!(Unknown {
                    provider: id,
                    error: "unknown provider",
                })
            )
        } else {
            format!("Unknown provider: {id}\n\n{}", available(&known))
        };
        return Ok(Output {
            stdout: out,
            code: if op == "status" { 2 } else { 0 },
            ..Output::default()
        });
    }
    let mut out = String::new();
    let mut records = Vec::new();
    let mut rows = Vec::new();
    let mut code = 0;
    for (&id, &(label, base)) in &known {
        if selected.is_some_and(|sel| sel != id) {
            continue;
        }
        match op {
            "logout" if args.flag("console") => {
                let Verdict { status } =
                    send(&endpoint, id, "logout", Method::POST, Some(console()))?;
                let text = if status == Some(SignInStatus::LoggedOut) {
                    "Disconnected the Alibaba Cloud account. The API key stays."
                } else {
                    "No Alibaba Cloud account was connected."
                };
                let _ = writeln!(out, "  {label}: {text}");
            }
            "logout" => {
                send::<IgnoredAny>(&endpoint, id, "logout", Method::POST, None)?;
                let _ = writeln!(
                    out,
                    "  Logged out of {label}. Credentials cleared; provider stays configured."
                );
            }
            "auth" => return login(&endpoint, id, label, args.flag("console")),
            "limits" => limits(&endpoint, id, label, &mut out),
            "status" | "list" => {
                let StatusAnswer { status } = send(&endpoint, id, "status", Method::GET, None)?;
                let known = Status::deserialize(&status).map_err(io::Error::other)?;
                let record = Record::new(id, label, known);
                if selected.is_some() {
                    code = record.code();
                }
                if op == "list" {
                    rows.push(list_row(&endpoint, &record, base));
                } else if !json_out && !quiet {
                    status_text(&mut out, base, &record, &status);
                    limit_lines(&limit_report(&endpoint, id), &mut out);
                    out.push('\n');
                }
                records.push(record);
            }
            _ => return Ok(Output::unimplemented()),
        }
    }
    if op == "list" {
        if rows.is_empty() {
            return Ok(Output::stdout("No providers registered.\n"));
        }
        let mut text = String::from("\n  Providers\n\n");
        table::render(
            &mut text,
            &[
                table::Column::left("ID", 18),
                table::Column::left("Label", 28),
                table::Column::left("Auth", 6),
                table::Column::right("Catalog RPM", 11),
                table::Column::right("Catalog TPM", 12),
                table::Column::left("Base URL", 36),
            ],
            &rows,
        );
        let _ = write!(text, "\n  {} provider(s)\n\n", rows.len());
        return Ok(Output::stdout(text));
    }
    if json_out && !quiet {
        out = format!(
            "{}\n",
            if selected.is_some() {
                json!(records.pop())
            } else {
                json!(records)
            }
        );
    } else if out.is_empty() && !quiet && !json_out {
        out.push_str("No providers registered.\n");
    }
    Ok(Output {
        stdout: out,
        code,
        ..Output::default()
    })
}

/// A status key as a label: `account_type` is `Account type`.
fn entry_label(key: &str) -> String {
    let text = key.replace(['-', '_'], " ").to_lowercase();
    let mut chars = text.chars();
    chars.next().map_or_else(String::new, |first| {
        first.to_uppercase().chain(chars).collect()
    })
}

/// A status value as text: maps as `k: v` in key order, lists joined with commas.
fn status_value(value: &Value) -> String {
    match value {
        Value::Null => String::new(),
        Value::String(s) => s.clone(),
        Value::Object(map) => {
            let mut fields: Vec<_> = map.iter().collect();
            fields.sort_by(|a, b| a.0.cmp(b.0));
            fields
                .into_iter()
                .map(|(k, v)| format!("{k}: {}", status_value(v)))
                .collect::<Vec<_>>()
                .join(", ")
        }
        Value::Array(items) => items
            .iter()
            .map(status_value)
            .collect::<Vec<_>>()
            .join(", "),
        Value::Bool(_) | Value::Number(_) => value.to_string(),
    }
}

/// A row of the `providers list` table.
fn list_row(endpoint: &Endpoint, record: &Record, base: Option<&str>) -> Vec<String> {
    let RateLimits { rpm, tpm } = limit_report(endpoint, &record.provider).catalog;
    let number = |rate: Option<u64>| rate.map_or_else(|| "-".to_owned(), |n| n.to_string());
    vec![
        record.provider.clone(),
        record.label.clone(),
        record.state.wire().to_owned(),
        number(rpm),
        number(tpm),
        base.unwrap_or("-").to_owned(),
    ]
}

/// The status text of one provider, without its limits.
fn status_text(
    out: &mut String,
    base: Option<&str>,
    record: &Record,
    status: &serde_json::Map<String, Value>,
) {
    let _ = write!(out, "\n  {} Provider Status\n{RULE}", record.label);
    if let Some(base) = base {
        let _ = writeln!(out, "  Base URL:       {base}");
    }
    let _ = writeln!(out, "  Authenticated:  {}", record.summary());
    let mut fields: Vec<_> = status.iter().collect();
    fields.sort_by(|a, b| a.0.cmp(b.0));
    for (key, value) in fields {
        if matches!(
            key.as_str(),
            "is_authenticated" | "is_loading" | "auth_state"
        ) {
            continue;
        }
        let name = format!("{}:", entry_label(key));
        let _ = writeln!(out, "  {name:<15}{}", status_value(value));
    }
}

/// The limit report of a provider. A failed request is a report with its error.
fn limit_report(endpoint: &Endpoint, id: &str) -> Report {
    match send(endpoint, id, "limits", Method::GET, None) {
        Ok(ReportAnswer { report }) => report,
        Err(error) => Report {
            status: "error".into(),
            error: Some(Problem::Text(error.to_string())),
            ..Report::default()
        },
    }
}

fn limit_window(window: &Window) -> Option<String> {
    let mut text = window.kind.clone()?;
    if let Some(unit) = &window.unit {
        let _ = write!(text, " {}/{unit}", window.size.unwrap_or(1));
    }
    if let Some(ms) = window.resets_at {
        let _ = write!(text, ", resets {}", table::date(ms));
    }
    Some(text)
}

/// An amount with two decimals at most: `3` or `12.37`.
fn amount(n: f64) -> String {
    ((n * 100.0).round() / 100.0).to_string()
}

fn limit_row(row: &Quota) -> String {
    let quota = if row.is_unlimited {
        Some("unlimited".to_owned())
    } else if let Some(limit) = row.limit {
        let used = row.used.map(|used| format!("{}/", amount(used)));
        let left = row
            .remaining
            .map(|left| format!(" ({} left)", amount(left)));
        Some(format!(
            "{}{}{}",
            used.unwrap_or_default(),
            amount(limit),
            left.unwrap_or_default()
        ))
    } else {
        row.used.map(|used| format!("used {}", amount(used)))
    };
    let attrs: Vec<String> = [
        row.scope.clone(),
        row.kind.clone(),
        row.window.as_ref().and_then(limit_window),
    ]
    .into_iter()
    .flatten()
    .collect();
    let mut text = row.label.clone();
    if !attrs.is_empty() {
        let _ = write!(text, " [{}]", attrs.join(", "));
    }
    if let Some(quota) = quota {
        let _ = write!(text, ": {quota}");
    }
    if let Some(note) = &row.note {
        let _ = write!(text, " - {note}");
    }
    text
}

/// The limit lines of `providers status` and `providers limits`.
fn limit_lines(report: &Report, out: &mut String) {
    let _ = writeln!(out, "  Limits status: {}", report.status);
    let RateLimits { rpm, tpm } = report.catalog;
    for (rate, name) in [(rpm, "RPM"), (tpm, "TPM")] {
        if let Some(rate) = rate {
            let _ = writeln!(out, "  Catalog {name}:    {rate}");
        }
    }
    if report.dynamic.limits.is_empty() {
        out.push_str("  Dynamic limits: none reported\n");
    } else {
        out.push_str("  Dynamic limits:\n");
        for row in &report.dynamic.limits {
            let _ = writeln!(out, "    - {}", limit_row(row));
        }
    }
    if let Some(note) = &report.dynamic.note {
        let _ = writeln!(out, "  Note:           {note}");
    }
    if rpm.or(tpm).is_some() {
        out.push_str(
            "  Catalog RPM / TPM come from catalog metadata, not live account quota usage.\n",
        );
    }
    if let Some(error) = &report.error {
        let _ = writeln!(out, "  Error:          {}", error.message());
    }
}

fn send<T: DeserializeOwned>(
    endpoint: &Endpoint,
    id: &str,
    route: &str,
    method: Method,
    body: Option<Value>,
) -> io::Result<T> {
    let path = format!("/v1/providers/{}/{route}", escaped(id));
    endpoint.request_for(SLOW, method, &path, body)
}

fn limits(endpoint: &Endpoint, id: &str, label: &str, out: &mut String) {
    let _ = write!(out, "\n  {label} Limits\n{RULE}");
    limit_lines(&limit_report(endpoint, id), out);
    out.push('\n');
}

/// The start of a sign-in.
#[derive(Serialize)]
struct Start {
    purpose: SignInPurpose,
}

/// A sign-in that runs.
#[derive(Serialize)]
struct Step<'a> {
    flow_id: &'a str,
}

/// The end of a sign-in, with the secret that the person typed.
#[derive(Serialize)]
struct Complete<'a> {
    flow_id: &'a str,
    #[serde(flatten)]
    secret: Secret<'a>,
    /// The other fields that the provider asks for, by their ids.
    #[serde(flatten)]
    fields: BTreeMap<&'a str, String>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Secret<'a> {
    RedirectUrl(&'a str),
    ApiKey(&'a str),
}

/// The body that picks the cloud account sign-in of a provider.
fn console() -> Value {
    json!(Start {
        purpose: SignInPurpose::Console,
    })
}

/// Poll a sign-in that the gateway finishes itself, such as a browser callback.
fn poll(
    call: &dyn Fn(&str, Value) -> io::Result<Verdict>,
    key: &str,
    delay: Duration,
) -> io::Result<()> {
    let expires = Instant::now() + Duration::from_secs(900);
    loop {
        thread::sleep(delay);
        if Instant::now() >= expires {
            return Err(argument("Provider sign-in expired."));
        }
        match call("auth/poll", json!(Step { flow_id: key }))?.status {
            Some(SignInStatus::Ok) => return Ok(()),
            Some(SignInStatus::Pending) => {}
            _ => return Err(argument("Provider sign-in failed.")),
        }
    }
}

fn login(endpoint: &Endpoint, id: &str, label: &str, cloud: bool) -> io::Result<Output> {
    let flow: Flow = send(
        endpoint,
        id,
        "auth/start",
        Method::POST,
        cloud.then(console),
    )?;
    let key = flow.flow_id.as_str();
    let call = |route: &str, body: Value| -> io::Result<Verdict> {
        send(endpoint, id, route, Method::POST, Some(body))
    };
    let run = || -> io::Result<()> {
        if let Some(url) = &flow.url {
            println!("Open this URL in your browser: {url}");
        }
        if flow.kind == Some(SignInKind::Device) {
            let code = flow
                .user_code
                .as_ref()
                .ok_or_else(|| argument("The provider did not return a user code."))?;
            println!("Enter code: {code}");
            let delay = flow.interval_ms.unwrap_or(5000).clamp(1000, 60_000);
            return poll(&call, key, Duration::from_millis(delay));
        }
        // The gateway receives the Alibaba Cloud callback itself when its port is free.
        if flow.purpose == Some(SignInPurpose::Console)
            && flow.callback_mode == Some(CallbackMode::Loopback)
        {
            return poll(&call, key, Duration::from_secs(1));
        }
        let prompt = match flow.kind {
            Some(SignInKind::Pkce) => "Paste the redirect URL: ",
            Some(SignInKind::ApiKey) => "Enter the API key: ",
            Some(SignInKind::Device) | None => {
                return Err(argument("The provider sign-in mode is not supported."));
            }
        };
        if endpoint.local_pid.is_none() {
            // Do not send a pasted credential over a remote cleartext HTTP route.
            return Err(argument(
                "Run this command on the machine that runs the gateway.",
            ));
        }
        let value = secret_input(prompt)?;
        let value = value.trim_end();
        let secret = if flow.kind == Some(SignInKind::Pkce) {
            Secret::RedirectUrl(value)
        } else {
            Secret::ApiKey(value)
        };
        let mut fields = BTreeMap::new();
        for input in &flow.fields {
            let prompt = if input.optional {
                format!("Enter the {} (optional, Enter skips): ", input.label)
            } else {
                format!("Enter the {}: ", input.label)
            };
            let value = secret_input(&prompt)?;
            if !value.trim().is_empty() {
                fields.insert(input.id.as_str(), value.trim().to_owned());
            }
        }
        let body = Complete {
            flow_id: key,
            secret,
            fields,
        };
        if call("auth/complete", json!(body))?.status == Some(SignInStatus::Ok) {
            Ok(())
        } else {
            Err(argument("Provider sign-in failed."))
        }
    };
    if let Err(err) = run() {
        let _ = call("auth/cancel", json!(Step { flow_id: key }));
        return Err(err);
    }
    Ok(Output::stdout(format!("  Signed in to {label}.\n")))
}

fn secret_input(prompt: &str) -> io::Result<String> {
    if !io::stdin().is_terminal() {
        let mut input = String::new();
        io::stdin().lock().take(16_384).read_line(&mut input)?;
        return Ok(input);
    }
    #[cfg(unix)]
    {
        let stty = |arg| {
            Command::new("stty")
                .arg(arg)
                .stdout(Stdio::piped())
                .stderr(Stdio::null())
                .output()
        };
        let mode = stty("-g")?;
        let saved = std::str::from_utf8(&mode.stdout).unwrap_or("").trim();
        if !mode.status.success() || saved.is_empty() || !stty("-echo")?.status.success() {
            return Err(argument("Cannot hide terminal input."));
        }
        struct Restore<'a>(&'a str);
        impl Drop for Restore<'_> {
            fn drop(&mut self) {
                let _ = Command::new("stty").arg(self.0).status();
            }
        }
        let restore = Restore(saved);
        eprint!("{prompt}");
        io::stderr().flush()?;
        let mut input = String::new();
        let result = io::stdin().lock().take(16_384).read_line(&mut input);
        drop(restore);
        eprintln!();
        result.map(|_| input)
    }
    #[cfg(not(unix))]
    {
        let _ = prompt;
        Err(argument("Use a private input stream for provider sign-in."))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::provider::{
        LimitKind, LimitPrecision, LimitRow, LimitScope, LimitSource, LimitsReport, ReportStatus,
    };

    /// The provider list and limit lines in the words and order of Vis.
    #[test]
    fn vis_provider_text() {
        let mut known = BTreeMap::new();
        known.insert("anthropic-coding-plan", ("Anthropic (Subscription)", None));
        known.insert("openai", ("OpenAI", Some("https://api.openai.com/v1")));
        assert_eq!(
            available(&known),
            "Available providers:\n  anthropic-coding-plan  Anthropic (Subscription)\n  openai                 OpenAI\n"
        );
        let mut out = String::new();
        let report = |report: Value| -> Report { serde_json::from_value(report).unwrap() };
        limit_lines(
            &report(
                json!({"status":"ok","static":{"rpm":60},"dynamic":{"limits":[
                {"label":"Requests","scope":"account","used":3,"limit":10,"remaining":7}
            ],"note":"Live."}}),
            ),
            &mut out,
        );
        assert_eq!(
            out,
            "  Limits status: ok\n  Catalog RPM:    60\n  Dynamic limits:\n    - Requests [account]: 3/10 (7 left)\n  Note:           Live.\n  Catalog RPM / TPM come from catalog metadata, not live account quota usage.\n"
        );
        let mut out = String::new();
        limit_lines(
            &report(json!({"status":"unsupported","static":{},"dynamic":{"limits":[]}})),
            &mut out,
        );
        assert_eq!(
            out,
            "  Limits status: unsupported\n  Dynamic limits: none reported\n"
        );
        assert_eq!(entry_label("account_type"), "Account type");
        assert_eq!(status_value(&json!({"b":1,"a":["x","y"]})), "a: x, y, b: 1");
    }

    /// The gateway writes each amount with a decimal point: `10.0`.
    #[test]
    fn a_limit_shows_its_amounts() {
        let row = |label: &str, kind, [used, limit, remaining]: [f64; 3]| LimitRow {
            used: Some(used),
            limit: Some(limit),
            remaining: Some(remaining),
            ..LimitRow::new(
                label.into(),
                label.into(),
                LimitScope::Account,
                kind,
                LimitPrecision::Exact,
                LimitSource::ProviderApi,
                false,
            )
        };
        let report = LimitsReport::new(
            "test".into(),
            ReportStatus::Ok,
            0,
            RateLimits::default(),
            vis_contract::provider::Quota::new(vec![
                row("Requests", LimitKind::Requests, [3.0, 10.0, 7.0]),
                row("Extra usage", LimitKind::Usd, [12.37, 50.0, 50.0 - 12.37]),
            ]),
        );
        let mut out = String::new();
        limit_lines(&serde_json::from_value(json!(report)).unwrap(), &mut out);
        assert_eq!(
            out,
            "  Limits status: ok\n  Dynamic limits:\n    - Requests [account, requests]: 3/10 (7 left)\n    - Extra usage [account, usd]: 12.37/50 (37.63 left)\n"
        );
    }

    #[test]
    fn auth_projection_excludes_credentials_and_distinguishes_saved_keys() {
        let record = |status: Value| {
            json!(Record::new(
                "test",
                "Test",
                Status::deserialize(status).unwrap()
            ))
        };
        assert_eq!(
            record(json!({"is_authenticated":true,"token":"not a real credential"})),
            json!({"provider":"test","label":"Test","state":"unverified","authenticated":true})
        );
        let rejected = json!({"is_authenticated":true,"auth_state":"rejected"});
        assert_eq!(record(rejected)["authenticated"], false);
        let newer = json!({"is_authenticated":true,"auth_state":"a word of a newer gateway"});
        assert_eq!(record(newer)["state"], "unverified");
    }

    #[test]
    fn the_help_of_status_names_the_keys_and_the_states_of_the_output() {
        let words = ["providers", "status", "--help"].map(str::to_owned);
        let (_, vis_cli::Command::Display(help)) = vis_cli::parse(words) else {
            panic!("no help");
        };
        let words = |start: &str| -> Vec<&str> {
            let mut lines = help.stdout.lines().map(str::trim);
            let line = lines.find_map(|line| line.strip_prefix(start)).unwrap();
            line.split([' ', ',', '.'])
                .filter(|word| !["", "and", "when", "known"].contains(word))
                .collect()
        };
        let status = json!({"is_authenticated":true,"error":"No answer."});
        let status = Status::deserialize(status).unwrap();
        let record = json!(Record::new("test", "Test", status));
        let mut named = words("Keys: ");
        named.sort_unstable();
        let mut keys: Vec<_> = record.as_object().unwrap().keys().collect();
        keys.sort();
        assert_eq!(named, keys);
        let states = words("state is ");
        for state in [
            AuthState::Degraded,
            AuthState::Rejected,
            AuthState::SignedOut,
            AuthState::Unverified,
            AuthState::Verified,
        ] {
            assert!(states.contains(&state.wire()), "{}", state.wire());
        }
    }

    #[test]
    fn a_sign_in_of_a_newer_gateway_still_reads() {
        let flow = json!({"flow_id":"f","kind":"new","callback_mode":"new","purpose":"new"});
        let flow = Flow::deserialize(flow).unwrap();
        assert!(flow.kind.is_none() && flow.callback_mode.is_none() && flow.purpose.is_none());
        let verdict = Verdict::deserialize(json!({"status":"new"})).unwrap();
        assert_eq!(verdict.status, None);
    }
}
