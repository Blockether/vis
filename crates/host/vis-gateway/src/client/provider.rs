use super::*;
#[cfg(unix)]
use std::io::Write as _;
use std::{
    collections::BTreeMap,
    fmt::Write as _,
    io::{BufRead, IsTerminal, Read as _},
};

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
    if let Some(id) = selected
        && !known.contains_key(id)
    {
        if op == "limits"
            && presets["presets"]
                .as_array()
                .is_some_and(|p| p.iter().any(|r| r["id"] == id))
        {
            let mut out = String::new();
            limits(&endpoint, id, id, &mut out)?;
            return Ok(Output::stdout(out));
        }
        let mut out = if args.flag("quiet") {
            String::new()
        } else if args.flag("json") {
            format!("{}\n", json!({"provider":id,"error":"unknown provider"}))
        } else {
            format!("Unknown provider: {id}\n\n")
        };
        if !args.flag("json") && !args.flag("quiet") {
            if known.is_empty() {
                out.push_str("No providers registered.\n");
            } else {
                let _ = writeln!(
                    out,
                    "Registered providers: {}",
                    known.keys().copied().collect::<Vec<_>>().join(", ")
                );
            }
        }
        return Ok(Output {
            stdout: out,
            code: if op == "status" { 2 } else { 0 },
            ..Output::default()
        });
    }
    let mut out = String::new();
    let mut records = Vec::new();
    let mut code = 0;
    for (&id, &(label, base)) in &known {
        if selected.is_some_and(|sel| sel != id) {
            continue;
        }
        match op {
            "logout" => {
                send(&endpoint, id, "logout", Method::POST, None)?;
                let _ = writeln!(
                    out,
                    "  Logged out of {label}. Credentials cleared; provider stays configured."
                );
            }
            "auth" => return login(&endpoint, id, label),
            "limits" => limits(&endpoint, id, label, &mut out)?,
            "status" | "list" => {
                let value = send(&endpoint, id, "status", Method::GET, None)?;
                let status = &value["status"];
                let record = auth_record(id, label, status);
                let state = record["state"].as_str().unwrap_or("unverified");
                let authenticated = record["authenticated"] == true;
                let summary = match (state, authenticated) {
                    ("verified", _) => "verified",
                    ("rejected", _) => "rejected",
                    ("degraded", _) => "usable; live check unavailable",
                    (_, true) => "saved, not verified",
                    _ => "not verified",
                };
                if selected.is_some() {
                    code = if state == "verified" {
                        0
                    } else if authenticated {
                        4
                    } else {
                        3
                    };
                }
                if !args.flag("json") && !args.flag("quiet") {
                    if op == "list" {
                        if out.is_empty() {
                            out.push_str("\n  Providers\n");
                        }
                        let _ = writeln!(
                            out,
                            "  {id:<22} {label:<25} {summary:<24} {}",
                            base.unwrap_or("-")
                        );
                    } else {
                        let _ = writeln!(
                            out,
                            "\n  {label} Provider Status\n  Authenticated:  {summary}"
                        );
                        limits(&endpoint, id, label, &mut out)?;
                    }
                }
                records.push(record);
            }
            _ => return Ok(Output::unimplemented()),
        }
    }
    if args.flag("json") && !args.flag("quiet") {
        out = format!(
            "{}\n",
            if selected.is_some() {
                records.pop().unwrap_or(Value::Null)
            } else {
                json!(records)
            }
        );
    } else if out.is_empty() && !args.flag("quiet") {
        out.push_str("No providers registered.\n");
    }
    Ok(Output {
        stdout: out,
        code,
        ..Output::default()
    })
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

fn limits(endpoint: &Endpoint, id: &str, label: &str, out: &mut String) -> io::Result<()> {
    let data = send(endpoint, id, "limits", Method::GET, None)?;
    let report = &data["report"];
    let _ = writeln!(out, "\n  {label} Limits");
    if let Some(fields) = report["static"].as_object() {
        for (k, v) in fields {
            let _ = writeln!(out, "  {k}: {v}");
        }
    }
    if let Some(note) = report["dynamic"]["note"].as_str() {
        let _ = writeln!(out, "  {note}");
    }
    if let Some(rows) = report["dynamic"]["limits"].as_array() {
        for row in rows {
            let _ = writeln!(out, "  {row}");
        }
    }
    Ok(())
}

fn login(endpoint: &Endpoint, id: &str, label: &str) -> io::Result<Output> {
    let flow = send(endpoint, id, "auth/start", Method::POST, None)?;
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
            let expires = Instant::now() + Duration::from_secs(900);
            loop {
                thread::sleep(delay);
                if Instant::now() >= expires {
                    return Err(argument("Provider sign-in expired."));
                }
                let answer = call("auth/poll", json!({"flow_id":key}))?;
                match answer["status"].as_str() {
                    Some("ok") => return Ok(()),
                    Some("pending") => {}
                    _ => return Err(argument("Provider sign-in failed.")),
                }
            }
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
        if call(
            "auth/complete",
            json!({"flow_id":key,(field):value.trim_end()}),
        )?["status"]
            == "ok"
        {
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
