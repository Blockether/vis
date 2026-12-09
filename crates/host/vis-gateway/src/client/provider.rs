use super::*;
#[cfg(unix)]
use std::io::Write as _;
use std::{
    collections::BTreeMap,
    fmt::Write as _,
    io::{BufRead, IsTerminal, Read as _},
};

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

/// The `Authenticated:` reading of a status record.
fn summary(record: &Value) -> &'static str {
    match (
        record["state"].as_str().unwrap_or("unverified"),
        record["authenticated"] == true,
    ) {
        ("verified", _) => "verified",
        ("rejected", _) => "rejected",
        ("degraded", _) => "usable; live check unavailable",
        (_, true) => "saved, not verified",
        _ => "not verified",
    }
}

const RULE: &str = "  ─────────────────────────────────\n";

pub(super) fn execute(globals: &Globals, op: &str, args: &Arguments) -> io::Result<Output> {
    let endpoint = attached(globals, args)?;
    let selected = args.value("provider");
    let catalog = endpoint.request(Method::GET, "/v1/models", None)?;
    let presets = endpoint.request(Method::GET, "/v1/provider-presets", None)?;
    let known: BTreeMap<_, _> = catalog["providers"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| {
            let id = row["id"].as_str()?;
            let preset = presets["presets"]
                .as_array()
                .into_iter()
                .flatten()
                .find(|p| p["id"] == id);
            let label = row["label"]
                .as_str()
                .or_else(|| preset.and_then(|p| p["label"].as_str()))
                .unwrap_or(id);
            let base = row["base_url"]
                .as_str()
                .or_else(|| preset.and_then(|p| p["base_url"].as_str()));
            Some((id, (label, base)))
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
        if op == "limits"
            && presets["presets"]
                .as_array()
                .is_some_and(|p| p.iter().any(|r| r["id"] == id))
        {
            let mut out = String::new();
            limits(&endpoint, id, id, &mut out);
            return Ok(Output::stdout(out));
        }
        let out = if quiet {
            String::new()
        } else if json_out {
            format!("{}\n", json!({"provider":id,"error":"unknown provider"}))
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
                let answer = send(&endpoint, id, "logout", Method::POST, Some(console()))?;
                let text = if answer.get("status").and_then(Value::as_str) == Some("logged-out") {
                    "Disconnected the Alibaba Cloud account. The API key stays."
                } else {
                    "No Alibaba Cloud account was connected."
                };
                let _ = writeln!(out, "  {label}: {text}");
            }
            "logout" => {
                send(&endpoint, id, "logout", Method::POST, None)?;
                let _ = writeln!(
                    out,
                    "  Logged out of {label}. Credentials cleared; provider stays configured."
                );
            }
            "auth" => return login(&endpoint, id, label, args.flag("console")),
            "limits" => limits(&endpoint, id, label, &mut out),
            "status" | "list" => {
                let value = send(&endpoint, id, "status", Method::GET, None)?;
                let status = &value["status"];
                let record = auth_record(id, label, status);
                let state = record
                    .get("state")
                    .and_then(Value::as_str)
                    .unwrap_or("unverified");
                let authenticated = record.get("authenticated") == Some(&Value::Bool(true));
                if selected.is_some() {
                    code = status_code(state, authenticated);
                }
                if op == "list" {
                    rows.push(list_row(&endpoint, id, label, state, base));
                } else if !json_out && !quiet {
                    status_text(&mut out, label, base, &record, status);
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
                records.pop().unwrap_or(Value::Null)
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

/// The exit code of `providers status ID`: 0 verified, 4 signed in but not
/// verified, 3 not signed in.
const fn status_code(state: &str, authenticated: bool) -> u8 {
    if matches!(state.as_bytes(), b"verified") {
        0
    } else if authenticated {
        4
    } else {
        3
    }
}

/// A row of the `providers list` table.
fn list_row(
    endpoint: &Endpoint,
    id: &str,
    label: &str,
    state: &str,
    base: Option<&str>,
) -> Vec<String> {
    let report = limit_report(endpoint, id);
    let number = |key: &str| {
        report
            .get("static")
            .and_then(|s| s.get(key))
            .and_then(Value::as_i64)
            .map_or_else(|| "-".to_owned(), |n| n.to_string())
    };
    vec![
        id.to_owned(),
        label.to_owned(),
        state.to_owned(),
        number("rpm"),
        number("tpm"),
        base.unwrap_or("-").to_owned(),
    ]
}

/// The status text of one provider, without its limits.
fn status_text(out: &mut String, label: &str, base: Option<&str>, record: &Value, status: &Value) {
    let _ = write!(out, "\n  {label} Provider Status\n{RULE}");
    if let Some(base) = base {
        let _ = writeln!(out, "  Base URL:       {base}");
    }
    let _ = writeln!(out, "  Authenticated:  {}", summary(record));
    let Some(fields) = status.as_object() else {
        return;
    };
    let mut fields: Vec<_> = fields.iter().collect();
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
fn limit_report(endpoint: &Endpoint, id: &str) -> Value {
    match send(endpoint, id, "limits", Method::GET, None) {
        Ok(data) => data["report"].clone(),
        Err(error) => json!({
            "status": "error",
            "static": {},
            "dynamic": {"limits": []},
            "error": {"message": error.to_string()},
        }),
    }
}

fn limit_window(window: &Value) -> Option<String> {
    let kind = window["kind"].as_str()?;
    let mut text = kind.to_owned();
    if let Some(unit) = window["unit"].as_str() {
        let size = window["size"].as_i64().unwrap_or(1);
        let _ = write!(text, " {size}/{unit}");
    }
    if let Some(ms) = window["resets_at_ms"].as_i64() {
        let _ = write!(text, ", resets {}", table::date(ms));
    }
    Some(text)
}

fn limit_row(row: &Value) -> String {
    let number = |key: &str| row[key].as_i64();
    let quota = if row["is_unlimited"] == true {
        Some("unlimited".to_owned())
    } else if let Some(limit) = number("limit") {
        Some(format!(
            "{}{limit}{}",
            number("used").map_or_else(String::new, |used| format!("{used}/")),
            number("remaining").map_or_else(String::new, |left| format!(" ({left} left)"))
        ))
    } else {
        number("used").map(|used| format!("used {used}"))
    };
    let attrs: Vec<String> = [
        row["scope"].as_str().map(str::to_owned),
        row["kind"].as_str().map(str::to_owned),
        limit_window(&row["window"]),
    ]
    .into_iter()
    .flatten()
    .collect();
    let mut text = row["label"].as_str().unwrap_or_default().to_owned();
    if !attrs.is_empty() {
        let _ = write!(text, " [{}]", attrs.join(", "));
    }
    if let Some(quota) = quota {
        let _ = write!(text, ": {quota}");
    }
    if let Some(note) = row["note"].as_str() {
        let _ = write!(text, " - {note}");
    }
    text
}

/// The limit lines of `providers status` and `providers limits`.
fn limit_lines(report: &Value, out: &mut String) {
    let _ = writeln!(
        out,
        "  Limits status: {}",
        report["status"].as_str().unwrap_or("error")
    );
    let catalog = report["static"].as_object().filter(|m| !m.is_empty());
    for (key, name) in [("rpm", "RPM"), ("tpm", "TPM")] {
        if let Some(value) = catalog.and_then(|m| m.get(key)).filter(|v| !v.is_null()) {
            let _ = writeln!(out, "  Catalog {name}:    {}", status_value(value));
        }
    }
    match report["dynamic"]["limits"].as_array() {
        Some(rows) if !rows.is_empty() => {
            out.push_str("  Dynamic limits:\n");
            for row in rows {
                let _ = writeln!(out, "    - {}", limit_row(row));
            }
        }
        _ => out.push_str("  Dynamic limits: none reported\n"),
    }
    if let Some(note) = report["dynamic"]["note"].as_str() {
        let _ = writeln!(out, "  Note:           {note}");
    }
    if catalog.is_some() {
        out.push_str(
            "  Catalog RPM / TPM come from catalog metadata, not live account quota usage.\n",
        );
    }
    if let Some(message) = report["error"]["message"].as_str() {
        let _ = writeln!(out, "  Error:          {message}");
    }
}

fn auth_record(id: &str, label: &str, status: &Value) -> Value {
    let state = status["auth_state"]
        .as_str()
        .filter(|s| matches!(*s, "verified" | "rejected" | "degraded" | "unverified"))
        .unwrap_or("unverified");
    let mut record = json!({"provider":id,"label":label,"state":state,"authenticated":state=="verified" || (state!="rejected" && status["is_authenticated"]==true)});
    for key in ["source", "account_type", "error"] {
        if let Some(s) = status[key].as_str()
            && let Some(fields) = record.as_object_mut()
        {
            fields.insert(key.into(), s.into());
        }
    }
    record
}

fn send(
    endpoint: &Endpoint,
    id: &str,
    route: &str,
    method: Method,
    body: Option<Value>,
) -> io::Result<Value> {
    let path = format!("/v1/providers/{}/{route}", history::escaped(id));
    let data = endpoint.raw_request(
        method,
        &path,
        body.map(|v| ("application/json", Bytes::from(v.to_string()))),
        Duration::from_secs(30),
        2_000_000,
    )?;
    serde_json::from_slice(&data)
        .map_err(|_| io::Error::other("The provider returned an invalid answer."))
}

fn limits(endpoint: &Endpoint, id: &str, label: &str, out: &mut String) {
    let _ = write!(out, "\n  {label} Limits\n{RULE}");
    limit_lines(&limit_report(endpoint, id), out);
    out.push('\n');
}

/// The body that picks the cloud account sign-in of a provider.
fn console() -> Value {
    json!({"purpose":"console"})
}

/// Poll a sign-in that the gateway finishes itself, such as a browser callback.
fn poll(
    call: &dyn Fn(&str, Value) -> io::Result<Value>,
    key: &str,
    delay: Duration,
) -> io::Result<()> {
    let expires = Instant::now() + Duration::from_secs(900);
    loop {
        thread::sleep(delay);
        if Instant::now() >= expires {
            return Err(argument("Provider sign-in expired."));
        }
        let answer = call("auth/poll", json!({"flow_id":key}))?;
        match answer.get("status").and_then(Value::as_str) {
            Some("ok") => return Ok(()),
            Some("pending") => {}
            _ => return Err(argument("Provider sign-in failed.")),
        }
    }
}

fn login(endpoint: &Endpoint, id: &str, label: &str, cloud: bool) -> io::Result<Output> {
    let flow = send(
        endpoint,
        id,
        "auth/start",
        Method::POST,
        cloud.then(console),
    )?;
    let key = flow["flow_id"]
        .as_str()
        .ok_or_else(|| argument("The provider did not return an auth flow."))?;
    let call = |route: &str, body: Value| send(endpoint, id, route, Method::POST, Some(body));
    let run = || -> io::Result<()> {
        let kind = flow["kind"].as_str().unwrap_or_default();
        if let Some(url) = flow["url"].as_str() {
            println!("Open this URL in your browser: {url}");
        }
        if kind == "device" {
            let code = flow["user_code"]
                .as_str()
                .ok_or_else(|| argument("The provider did not return a user code."))?;
            println!("Enter code: {code}");
            let delay = Duration::from_millis(
                flow["interval_ms"]
                    .as_u64()
                    .unwrap_or(5000)
                    .clamp(1000, 60_000),
            );
            return poll(&call, key, delay);
        }
        // The gateway receives the Alibaba Cloud callback itself when its port is free.
        if flow.get("purpose").and_then(Value::as_str) == Some("console")
            && flow.get("callback_mode").and_then(Value::as_str) == Some("loopback")
        {
            return poll(&call, key, Duration::from_secs(1));
        }
        if !matches!(kind, "pkce" | "api-key") {
            return Err(argument("The provider sign-in mode is not supported."));
        }
        if endpoint.local_pid.is_none() {
            // Do not send a pasted credential over a remote cleartext HTTP route.
            return Err(argument(
                "Run this command on the machine that runs the gateway.",
            ));
        }
        let value = secret_input(if kind == "pkce" {
            "Paste the redirect URL: "
        } else {
            "Enter the API key: "
        })?;
        let field = if kind == "pkce" {
            "redirect_url"
        } else {
            "api_key"
        };
        let mut body = serde_json::Map::new();
        body.insert("flow_id".into(), json!(key));
        body.insert(field.into(), json!(value.trim_end()));
        // An api-key flow can ask for more inputs, such as an optional AccessKey pair.
        let fields = flow.get("fields").and_then(Value::as_array);
        for extra in fields.into_iter().flatten() {
            let name = extra.get("id").and_then(Value::as_str);
            let label = extra.get("label").and_then(Value::as_str);
            let (Some(name), Some(label)) = (name, label) else {
                continue;
            };
            let optional = extra.get("optional").and_then(Value::as_bool) == Some(true);
            let prompt = if optional {
                format!("Enter the {label} (optional, Enter skips): ")
            } else {
                format!("Enter the {label}: ")
            };
            let value = secret_input(&prompt)?;
            if !value.trim().is_empty() {
                body.insert(name.into(), json!(value.trim()));
            }
        }
        let answer = call("auth/complete", Value::Object(body))?;
        if answer.get("status").and_then(Value::as_str) == Some("ok") {
            Ok(())
        } else {
            Err(argument("Provider sign-in failed."))
        }
    };
    if let Err(err) = run() {
        let _ = call("auth/cancel", json!({"flow_id":key}));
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
        limit_lines(
            &json!({"status":"ok","static":{"rpm":60},"dynamic":{"limits":[
                {"label":"Requests","scope":"account","used":3,"limit":10,"remaining":7}
            ],"note":"Live."}}),
            &mut out,
        );
        assert_eq!(
            out,
            "  Limits status: ok\n  Catalog RPM:    60\n  Dynamic limits:\n    - Requests [account]: 3/10 (7 left)\n  Note:           Live.\n  Catalog RPM / TPM come from catalog metadata, not live account quota usage.\n"
        );
        let mut out = String::new();
        limit_lines(
            &json!({"status":"unsupported","static":{},"dynamic":{"limits":[]}}),
            &mut out,
        );
        assert_eq!(
            out,
            "  Limits status: unsupported\n  Dynamic limits: none reported\n"
        );
        assert_eq!(entry_label("account_type"), "Account type");
        assert_eq!(status_value(&json!({"b":1,"a":["x","y"]})), "a: x, y, b: 1");
    }
    #[test]
    fn auth_projection_excludes_credentials_and_distinguishes_saved_keys() {
        let saved = auth_record(
            "test",
            "Test",
            &json!({"is_authenticated":true,"token":"not a real credential"}),
        );
        assert_eq!(
            saved,
            json!({"provider":"test","label":"Test","state":"unverified","authenticated":true})
        );
        let rejected = auth_record(
            "test",
            "Test",
            &json!({"is_authenticated":true,"auth_state":"rejected"}),
        );
        assert_eq!(rejected["authenticated"], false);
    }
}
