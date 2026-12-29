//! The `providers` commands.

use super::*;
#[cfg(unix)]
use std::io::Write as _;
use std::{
    collections::BTreeMap,
    fmt::Write as _,
    io::{BufRead, IsTerminal, Read as _},
};
use vis_contract::provider::{
    AuthState, AuthStatus, CallbackMode, ConsoleLink, LimitRow, LimitWindow, LimitsReport,
    ProviderLimits, ProviderPresets, ProviderStatus, RateLimits, RegisteredProvider, SignInAnswer,
    SignInFlow, SignInKind, SignInPurpose, SignInStatus,
};

/// The providers of the catalog. The commands do not read its models.
#[derive(Deserialize)]
struct Catalog {
    providers: Vec<RegisteredProvider>,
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
    fn new(id: &str, label: &str, status: AuthStatus) -> Self {
        let state = status.auth_state;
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

pub(super) fn execute(globals: &Globals, op: Providers, args: &Arguments) -> io::Result<Output> {
    let endpoint = attached(globals, args)?;
    let selected = args.value(Name::Provider);
    let Catalog { providers } = endpoint.get("/v1/models")?;
    let ProviderPresets { presets } = endpoint.get("/v1/provider-presets")?;
    let known: BTreeMap<_, _> = providers
        .iter()
        .map(|row| {
            let id = row.id.as_str();
            let preset = presets.iter().find(|preset| preset.id == id);
            let shown = preset.map_or((id, None), |preset| {
                (preset.label.as_str(), Some(preset.base_url.as_str()))
            });
            (id, shown)
        })
        .collect();
    let quiet = args.flag(Name::Quiet);
    let json_out = args.flag(Name::Json);
    let sign = match op {
        Providers::Auth => Some("auth"),
        Providers::Logout => Some("logout"),
        Providers::List | Providers::Status | Providers::Limits => None,
    };
    if let (None, Some(word)) = (selected, sign) {
        return Ok(Output::stdout(format!(
            "Usage: vis-agent providers {word} <provider>\n\n{}",
            available(&known)
        )));
    }
    if let Some(id) = selected
        && !known.contains_key(id)
    {
        if op == Providers::Limits && presets.iter().any(|preset| preset.id == id) {
            let mut out = String::new();
            limits(&endpoint, id, id, &mut out);
            return Ok(Output::stdout(out));
        }
        let out = if quiet {
            String::new()
        } else if json_out {
            format!(
                "{}\n",
                crate::json_text(&Unknown {
                    provider: id,
                    error: "unknown provider",
                })
            )
        } else {
            format!("Unknown provider: {id}\n\n{}", available(&known))
        };
        return Ok(Output {
            stdout: out,
            code: if op == Providers::Status { 2 } else { 0 },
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
            Providers::Logout if args.flag(Name::Console) => {
                let SignInAnswer { status, .. } =
                    send(&endpoint, id, "logout", Method::POST, Some(console()))?;
                let text = if status == SignInStatus::LoggedOut {
                    "Disconnected the Alibaba Cloud account. The API key stays."
                } else {
                    "No Alibaba Cloud account was connected."
                };
                let _ = writeln!(out, "  {label}: {text}");
            }
            Providers::Logout => {
                send::<IgnoredAny>(&endpoint, id, "logout", Method::POST, None)?;
                let _ = writeln!(
                    out,
                    "  Logged out of {label}. Credentials cleared; provider stays configured."
                );
            }
            Providers::Auth => return login(&endpoint, id, label, args.flag(Name::Console)),
            Providers::Limits => limits(&endpoint, id, label, &mut out),
            Providers::Status | Providers::List => {
                let ProviderStatus { status } = send(&endpoint, id, "status", Method::GET, None)?;
                let shown = status_details(&status);
                let record = Record::new(id, label, status);
                if selected.is_some() {
                    code = record.code();
                }
                if op == Providers::List {
                    rows.push(list_row(&endpoint, &record, base));
                } else if !json_out && !quiet {
                    status_text(&mut out, base, &record, &shown);
                    limit_lines(&limit_report(&endpoint, id), &mut out);
                    out.push('\n');
                }
                records.push(record);
            }
        }
    }
    if op == Providers::List {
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
        out = if selected.is_some() {
            crate::json_text(&records.pop())
        } else {
            crate::json_text(&records)
        };
        out.push('\n');
    } else if out.is_empty() && !quiet && !json_out {
        out.push_str("No providers registered.\n");
    }
    Ok(Output {
        stdout: out,
        code,
        ..Output::default()
    })
}

/// The lines of a status that has no field of its own in a [`Record`].
fn status_details(status: &AuthStatus) -> String {
    let AuthStatus {
        error,
        detail,
        console,
        ..
    } = status;
    let mut out = String::new();
    for (name, value) in [
        ("Console:", console.map(ConsoleLink::wire)),
        ("Detail:", detail.as_deref()),
        ("Error:", error.as_deref()),
    ] {
        if let Some(value) = value {
            let _ = writeln!(out, "  {name:<15}{value}");
        }
    }
    out
}

/// A row of the `providers list` table.
fn list_row(endpoint: &Endpoint, record: &Record, base: Option<&str>) -> Vec<String> {
    let RateLimits { rpm, tpm } = limit_report(endpoint, &record.provider)
        .map(|report| report.r#static)
        .unwrap_or_default();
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
fn status_text(out: &mut String, base: Option<&str>, record: &Record, details: &str) {
    let _ = write!(out, "\n  {} Provider Status\n{RULE}", record.label);
    if let Some(base) = base {
        let _ = writeln!(out, "  Base URL:       {base}");
    }
    let _ = writeln!(out, "  Authenticated:  {}", record.summary());
    out.push_str(details);
}

fn limit_report(endpoint: &Endpoint, id: &str) -> io::Result<LimitsReport> {
    let ProviderLimits { report } = send(endpoint, id, "limits", Method::GET, None)?;
    Ok(report)
}

fn limit_window(window: &LimitWindow) -> String {
    let mut text = window.kind.wire().to_owned();
    if let Some(unit) = window.unit {
        let _ = write!(text, " {}/{}", window.size.unwrap_or(1), unit.wire());
    }
    if let Some(ms) = window.resets_at {
        let _ = write!(text, ", resets {}", table::date(ms));
    }
    text
}

/// An amount with two decimals at most: `3` or `12.37`.
fn amount(n: f64) -> String {
    ((n * 100.0).round() / 100.0).to_string()
}

fn limit_row(row: &LimitRow) -> String {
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
    let mut text = format!("{} [{}, {}", row.label, row.scope.wire(), row.kind.wire());
    if let Some(window) = &row.window {
        let _ = write!(text, ", {}", limit_window(window));
    }
    text.push(']');
    if let Some(quota) = quota {
        let _ = write!(text, ": {quota}");
    }
    if let Some(note) = &row.note {
        let _ = write!(text, " - {note}");
    }
    text
}

/// The limit lines of `providers status` and `providers limits`.
fn limit_lines(report: &io::Result<LimitsReport>, out: &mut String) {
    let report = match report {
        Ok(report) => report,
        Err(error) => {
            let _ = writeln!(
                out,
                "  Limits status: error\n  Dynamic limits: none reported\n  Error:          {error}"
            );
            return;
        }
    };
    let _ = writeln!(out, "  Limits status: {}", report.status.wire());
    let RateLimits { rpm, tpm } = report.r#static;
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
        let _ = writeln!(out, "  Error:          {}", error.message);
    }
}

fn send<T: DeserializeOwned>(
    endpoint: &Endpoint,
    id: &str,
    route: &str,
    method: Method,
    body: Option<Bytes>,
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
fn console() -> Bytes {
    wire(&Start {
        purpose: SignInPurpose::Console,
    })
}

/// Poll a sign-in that the gateway finishes itself, such as a browser callback.
fn poll(
    call: &dyn Fn(&str, Bytes) -> io::Result<SignInAnswer>,
    key: &str,
    delay: Duration,
) -> io::Result<()> {
    let expires = Instant::now() + Duration::from_secs(900);
    loop {
        thread::sleep(delay);
        if Instant::now() >= expires {
            return Err(argument("Provider sign-in expired."));
        }
        match call("auth/poll", wire(&Step { flow_id: key }))?.status {
            SignInStatus::Ok => return Ok(()),
            SignInStatus::Pending => {}
            _ => return Err(argument("Provider sign-in failed.")),
        }
    }
}

fn login(endpoint: &Endpoint, id: &str, label: &str, cloud: bool) -> io::Result<Output> {
    let flow: SignInFlow = send(
        endpoint,
        id,
        "auth/start",
        Method::POST,
        cloud.then(console),
    )?;
    let key = flow.flow_id.as_str();
    let call = |route: &str, body: Bytes| -> io::Result<SignInAnswer> {
        send(endpoint, id, route, Method::POST, Some(body))
    };
    let run = || -> io::Result<()> {
        if let Some(url) = &flow.url {
            println!("Open this URL in your browser: {url}");
        }
        if flow.kind == SignInKind::Device {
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
            SignInKind::Pkce => "Paste the redirect URL: ",
            SignInKind::ApiKey | SignInKind::Device => "Enter the API key: ",
        };
        if endpoint.local_pid.is_none() {
            // Do not send a pasted credential over a remote cleartext HTTP route.
            return Err(argument(
                "Run this command on the machine that runs the gateway.",
            ));
        }
        let value = secret_input(prompt)?;
        let value = value.trim_end();
        let secret = if flow.kind == SignInKind::Pkce {
            Secret::RedirectUrl(value)
        } else {
            Secret::ApiKey(value)
        };
        let mut fields = BTreeMap::new();
        for input in flow.fields.iter().flatten() {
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
        if call("auth/complete", wire(&body))?.status == SignInStatus::Ok {
            Ok(())
        } else {
            Err(argument("Provider sign-in failed."))
        }
    };
    if let Err(err) = run() {
        let _ = call("auth/cancel", wire(&Step { flow_id: key }));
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
        LimitKind, LimitPrecision, LimitScope, LimitSource, Quota, ReportStatus, WindowKind,
        WindowUnit,
    };

    fn row(label: &str, kind: LimitKind, [used, limit, remaining]: [f64; 3]) -> LimitRow {
        LimitRow {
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
        }
    }

    fn lines(status: ReportStatus, rpm: Option<u64>, quota: Quota) -> String {
        let rates = RateLimits { rpm, tpm: None };
        let report = LimitsReport::new("test".into(), status, 0, rates, quota);
        let mut out = String::new();
        limit_lines(&Ok(report), &mut out);
        out
    }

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
        let mut hourly = row("Requests", LimitKind::Requests, [3.0, 10.0, 7.0]);
        hourly.window = Some(LimitWindow {
            unit: Some(WindowUnit::Hour),
            size: Some(5),
            ..LimitWindow::new(WindowKind::Rolling)
        });
        let quota = Quota {
            note: Some("Live.".into()),
            ..Quota::new(vec![hourly])
        };
        assert_eq!(
            lines(ReportStatus::Ok, Some(60), quota),
            "  Limits status: ok\n  Catalog RPM:    60\n  Dynamic limits:\n    - Requests [account, requests, rolling 5/hour]: 3/10 (7 left)\n  Note:           Live.\n  Catalog RPM / TPM come from catalog metadata, not live account quota usage.\n"
        );
        assert_eq!(
            lines(ReportStatus::Unsupported, None, Quota::new(Vec::new())),
            "  Limits status: unsupported\n  Dynamic limits: none reported\n"
        );
        let mut out = String::new();
        limit_lines(&Err(io::Error::other("No answer.")), &mut out);
        assert_eq!(
            out,
            "  Limits status: error\n  Dynamic limits: none reported\n  Error:          No answer.\n"
        );
        let status = AuthStatus {
            error: Some("No answer.".into()),
            console: Some(ConsoleLink::Linked),
            ..AuthStatus::new(AuthState::Rejected, true)
        };
        assert_eq!(
            status_details(&status),
            "  Console:       linked\n  Error:         No answer.\n"
        );
    }

    /// The gateway writes each amount with a decimal point: `10.0`.
    #[test]
    fn a_limit_shows_its_amounts() {
        let quota = Quota::new(vec![
            row("Requests", LimitKind::Requests, [3.0, 10.0, 7.0]),
            row("Extra usage", LimitKind::Usd, [12.37, 50.0, 50.0 - 12.37]),
        ]);
        assert_eq!(
            lines(ReportStatus::Ok, None, quota),
            "  Limits status: ok\n  Dynamic limits:\n    - Requests [account, requests]: 3/10 (7 left)\n    - Extra usage [account, usd]: 12.37/50 (37.63 left)\n"
        );
    }

    #[test]
    fn a_rejected_key_is_not_authenticated() {
        for (state, is_authenticated) in [
            (AuthState::Unverified, true),
            (AuthState::Rejected, false),
            (AuthState::Verified, true),
        ] {
            let record = Record::new("test", "Test", AuthStatus::new(state, true));
            assert_eq!(record.authenticated, is_authenticated, "{}", state.wire());
        }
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
        let status = AuthStatus {
            error: Some("No answer.".into()),
            ..AuthStatus::new(AuthState::Unverified, true)
        };
        let record = serde_json::json!(Record::new("test", "Test", status));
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
}
