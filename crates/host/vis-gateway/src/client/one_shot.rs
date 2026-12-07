use super::structured;
use super::*;
use std::io::Write as _;
use vis_codec::sse::{Decoder, Item};

static NULL: Value = Value::Null;

/// The field `key` of an object, or null.
fn at<'a>(value: &'a Value, key: &str) -> &'a Value {
    value.get(key).unwrap_or(&NULL)
}

/// Set the field `key` of an object. Other values do not change.
fn put(value: &mut Value, key: &str, item: impl Into<Value>) {
    if let Some(map) = value.as_object_mut() {
        map.insert(key.to_owned(), item.into());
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
    let mut endpoint = attached(globals, args)?;
    let mut registration = json!({"kind":"cli-client"});
    if endpoint.local_pid.is_some() {
        put(&mut registration, "pid", json!(process::id()));
    }
    let lease = endpoint.request(Method::POST, "/v1/clients", Some(registration))?;
    let id = at(&lease, "client_id")
        .as_str()
        .filter(|s| is_uuid(s))
        .ok_or_else(|| argument("The gateway did not return a client ID."))?;
    endpoint.lease = Some(id.into());
    let result = execute_session(&endpoint, globals, args, &plan);
    endpoint.lease = None;
    let _ = endpoint.request(Method::DELETE, &format!("/v1/clients/{id}"), None);
    result
}

fn execute_session(
    endpoint: &Endpoint,
    globals: &Globals,
    args: &Arguments,
    plan: &Plan,
) -> io::Result<Output> {
    let existing = args.value("session-id");
    let session = if let Some(id) = existing {
        if !is_uuid(id) {
            return Err(argument("Use a full session ID for this gateway."));
        }
        endpoint.request(Method::GET, &format!("/v1/sessions/{id}"), None)?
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
        let body = json!({"channel":"cli","title":args.value("name"),"root":root,"runtime_id":globals.runtime,
            "provider":args.value("provider"),"model":args.value("model"),"sources":sources,
            "extensions":values("extensions"),"tools":values("tools")});
        req(endpoint, Method::POST, "/v1/sessions", Some(body))?
    };
    let sid = at(&session, "id")
        .as_str()
        .filter(|s| is_uuid(s))
        .ok_or_else(|| argument("The gateway did not return a session ID."))?;
    let route = format!("/v1/sessions/{sid}");
    let result = with_toggles(endpoint, sid, &plan.toggles, existing.is_some(), || {
        let output = run(endpoint, sid, &route, args, plan.schema.as_ref())?;
        Ok(match args.value("trajectory") {
            Some(path) => trajectory(endpoint, &route, path, output),
            None => output,
        })
    });
    if existing.is_none() && !args.flag("persist") {
        let _ = endpoint.request(Method::DELETE, &route, None);
    }
    result
}

fn req(endpoint: &Endpoint, method: Method, path: &str, body: Option<Value>) -> io::Result<Value> {
    let answer = endpoint.raw_request(
        method,
        path,
        body.map(|b| ("application/json", Bytes::from(b.to_string()))),
        Duration::from_secs(30),
        2_000_000,
    )?;
    serde_json::from_slice(&answer).map_err(|_| argument("The gateway did not return JSON."))
}

fn run(
    endpoint: &Endpoint,
    sid: &str,
    route: &str,
    args: &Arguments,
    schema: Option<&Value>,
) -> io::Result<Output> {
    let prompt = args.value("prompt").unwrap_or_default();
    let Some(schema) = schema else {
        let plain = !args.flag("json") && !args.flag("code");
        let (value, streamed) = turn(endpoint, sid, route, prompt, plain)?;
        return Ok(answer(value, sid, args, streamed));
    };
    let mut request = format!("{prompt}\n\n{}", structured::instruction(schema));
    let mut attempt = 1;
    loop {
        let (mut value, _) = turn(endpoint, sid, route, &request, false)?;
        let status = at(&value, "status").as_str().unwrap_or("");
        let failed = formatted_error(&value).is_some()
            || !matches!(status, "completed" | "done")
            || has_error_block(&value);
        let checked = if failed {
            None
        } else {
            Some(structured::answer(schema, &answer_text(&value)))
        };
        let errors = match checked {
            Some(Ok(document)) => {
                put(&mut value, "structured", document);
                put(&mut value, "structured_attempts", attempt);
                return Ok(structured_output(value, sid, args));
            }
            Some(Err(errors)) if attempt < structured::ATTEMPTS => {
                request = structured::correction(schema, &errors);
                attempt = attempt.saturating_add(1);
                continue;
            }
            Some(Err(errors)) => {
                put(
                    &mut value,
                    "error",
                    format!(
                        "The answer does not match --json-schema after {attempt} {}.",
                        if attempt == 1 { "attempt" } else { "attempts" }
                    ),
                );
                put(&mut value, "status", "error");
                errors
            }
            None => Vec::new(),
        };
        put(&mut value, "structured_attempts", attempt);
        if !errors.is_empty() {
            put(&mut value, "schema_errors", json!(errors));
        }
        return Ok(structured_output(value, sid, args));
    }
}

/// Run one turn. Plain output streams the Markdown answer to stdout.
fn turn(
    endpoint: &Endpoint,
    sid: &str,
    route: &str,
    request: &str,
    plain: bool,
) -> io::Result<(Value, bool)> {
    let seq = endpoint.request(Method::GET, &format!("{route}/seq"), None)?;
    let cursor = at(&seq, "seq").as_u64().unwrap_or_default();
    let submit = req(
        endpoint,
        Method::POST,
        &format!("{route}/turns"),
        Some(json!({"request": request})),
    )?;
    let tid = at(&submit, "turn_id")
        .as_str()
        .filter(|id| is_uuid(id))
        .ok_or_else(|| argument("The gateway did not return a turn ID."))?;
    let events = format!("/v1/events?sids={sid}:{cursor}&app_patches=elided&app_opens=summary");
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    let mut streamed = false;
    let terminal = rt.block_on(async {
        let (response, driver) = tokio::time::timeout(
            Duration::from_secs(10),
            endpoint.send(Method::GET, &events, None, "text/event-stream"),
        )
        .await
        .map_err(|_| argument("Gateway event stream did not open."))??;
        let result = async {
            if !response.status().is_success()
                || !response
                    .headers()
                    .get("content-type")
                    .and_then(|v| v.to_str().ok())
                    .is_some_and(|v| v.starts_with("text/event-stream"))
            {
                return Err(io::Error::other(format!(
                    "Gateway event stream refused: HTTP {}.",
                    response.status()
                )));
            }
            let mut body = response.into_body();
            let mut parser = Decoder::new(4 * 1024 * 1024);
            while let Some(frame) = tokio::time::timeout(Duration::from_secs(90), body.frame())
                .await
                .map_err(|_| argument("No gateway events arrived."))?
            {
                let frame = frame.map_err(io::Error::other)?;
                let Ok(bytes) = frame.into_data() else {
                    continue;
                };
                for item in parser.push(&bytes).map_err(io::Error::other)? {
                    let Item::Event(frame) = item else {
                        continue;
                    };
                    let value: Value = serde_json::from_str(&frame.data).unwrap_or_default();
                    if at(&value, "turn_id") != tid {
                        continue;
                    }
                    match frame.event.as_str() {
                        "turn.completed" | "turn.failed" | "turn.cancelled" => {
                            return Ok(Some(value));
                        }
                        "content.block.delta" if plain && at(&value, "field") == "markdown" => {
                            if let Some(text) = at(&value, "text").as_str() {
                                let mut out = io::stdout().lock();
                                out.write_all(text.as_bytes())?;
                                out.flush()?;
                                streamed = true;
                            }
                        }
                        _ => {}
                    }
                }
            }
            Ok::<_, io::Error>(None)
        }
        .await;
        driver.abort();
        result
    })?;
    let value = match terminal {
        Some(terminal) if plain => terminal,
        _ => req(endpoint, Method::GET, &format!("{route}/turns/{tid}"), None)?,
    };
    Ok((value, streamed))
}

fn answer(mut value: Value, sid: &str, args: &Arguments, streamed: bool) -> Output {
    let status = at(&value, "status").as_str().unwrap_or("");
    let code = u8::from(!matches!(status, "completed" | "done"));
    let text = if args.flag("json") {
        put(&mut value, "session_id", sid);
        value.to_string()
    } else if args.flag("code") {
        return code_output(&value, code);
    } else if let Some(error) = formatted_error(&value) {
        error
    } else if streamed {
        String::new()
    } else {
        answer_text(&value)
    };
    Output {
        stdout: format!("{text}\n"),
        code,
        ..Output::default()
    }
}

/// The prose of the answer blocks.
fn answer_text(value: &Value) -> String {
    at(value, "content")
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|block| {
            at(block, "markdown").as_str().or_else(|| {
                if at(block, "type") == "text" {
                    at(block, "text").as_str()
                } else {
                    None
                }
            })
        })
        .collect::<Vec<_>>()
        .join("\n\n")
}

fn has_error_block(value: &Value) -> bool {
    at(value, "content")
        .as_array()
        .is_some_and(|blocks| blocks.iter().any(|block| at(block, "type") == "error"))
}

/// Without `--json`, stdout gets only the checked JSON document and errors go to stderr.
fn structured_output(mut value: Value, sid: &str, args: &Arguments) -> Output {
    let structured = value.get("structured").cloned();
    if args.flag("json") {
        put(&mut value, "session_id", sid);
        return Output {
            stdout: format!("{value}\n"),
            code: u8::from(structured.is_none()),
            ..Output::default()
        };
    }
    if let Some(document) = structured {
        return Output::stdout(format!("{document}\n"));
    }
    let mut lines: Vec<String> = Vec::new();
    let messages: Vec<String> = at(&value, "content")
        .as_array()
        .into_iter()
        .flatten()
        .filter(|block| at(block, "type") == "error")
        .filter_map(|block| at(block, "message").as_str())
        .filter(|text| !text.trim().is_empty())
        .map(format_error_text)
        .collect();
    let text = answer_text(&value);
    if let Some(error) = formatted_error(&value) {
        lines.push(error);
    } else if !messages.is_empty() {
        lines.extend(messages);
    } else if !text.trim().is_empty() {
        lines.push(text);
    } else {
        lines.push(format!(
            "ERROR: the run ended with status {} and no answer for --json-schema.",
            at(&value, "status").as_str().unwrap_or("unknown")
        ));
    }
    for line in at(&value, "schema_errors").as_array().into_iter().flatten() {
        lines.push(format!("  {}", line.as_str().unwrap_or_default()));
    }
    Output {
        stderr: format!("{}\n", lines.join("\n")),
        code: 1,
        ..Output::default()
    }
}

/// Report an unusable `--json-schema` value. With `--json`, the report is the envelope on stdout.
fn schema_error(json: bool, error: &structured::SchemaArgError) -> Output {
    if json {
        let mut envelope = json!({"status":"error","error":error.error});
        if !error.schema_errors.is_empty() {
            put(&mut envelope, "schema_errors", json!(error.schema_errors));
        }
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

/// The wire value of one `--toggles` pair for its setting row, as the Vis CLI checks it.
fn toggle_value(name: &str, raw: &str, row: &Value) -> io::Result<Value> {
    match at(row, "type").as_str() {
        Some("enum") => {
            let value = raw.strip_prefix(':').unwrap_or(raw);
            let choices = at(row, "choices").as_array();
            if choices.is_some_and(|choices| choices.iter().any(|c| c == value)) {
                Ok(value.into())
            } else {
                Err(argument(&format!("Invalid value for {name}: {raw}")))
            }
        }
        Some("string") => {
            if at(row, "editor") == "secret" {
                Err(argument(&format!(
                    "Secret setting {name} cannot be set on the command line. Use Settings."
                )))
            } else if raw.contains(['\n', '\r']) {
                Err(argument(&format!("Invalid value for {name}")))
            } else {
                Ok(raw.into())
            }
        }
        _ => match raw.to_lowercase().as_str() {
            "true" | "on" | "yes" | "1" => Ok(true.into()),
            "false" | "off" | "no" | "0" => Ok(false.into()),
            _ => Err(argument(&format!(
                "Boolean toggle {name} needs true/false, got: {raw}"
            ))),
        },
    }
}

fn setting_write(
    endpoint: &Endpoint,
    sid: &str,
    id: &str,
    value: Option<&Value>,
) -> io::Result<()> {
    let mut body = json!({"scope":"session","target_id":sid,"id":id,"action":"inherit"});
    if let Some(value) = value {
        put(&mut body, "action", "value");
        put(&mut body, "value", value.clone());
    }
    endpoint.request(Method::POST, "/v1/settings", Some(body))?;
    Ok(())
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
        for (name, raw) in toggles {
            let path = format!(
                "/v1/settings/{}?scope=session&target_id={sid}",
                media_encode(name)
            );
            let reply = endpoint.exchange(
                Method::GET,
                &path,
                None,
                Duration::from_secs(30),
                1_000_000,
                "application/json",
            )?;
            if reply.status == hyper::StatusCode::NOT_FOUND {
                return Err(argument(&format!("Unknown toggle: {name}")));
            }
            let row: Value = serde_json::from_slice(&reply.body).unwrap_or_default();
            if !reply.status.is_success() {
                return Err(http_error(reply.status, &row));
            }
            let value = toggle_value(name, raw, &row)?;
            let prior = (at(&row, "source") == "session").then(|| at(&row, "value").clone());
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

/// Write the session trajectory (ATIF) to `path` as a private file.
fn trajectory(endpoint: &Endpoint, route: &str, path: &str, mut output: Output) -> Output {
    let written = (|| {
        let document = endpoint.request(Method::GET, &format!("{route}/trajectory.json"), None)?;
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

fn media_encode(value: &str) -> String {
    let mut out = String::new();
    for byte in value.bytes() {
        if byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'.' | b'_' | b'~') {
            out.push(char::from(byte));
        } else {
            out.push_str(&format!("%{byte:02X}"));
        }
    }
    out
}

fn formatted_error(value: &Value) -> Option<String> {
    let error = value.get("error").filter(|error| !error.is_null())?;
    let text = error
        .as_str()
        .or(at(error, "message").as_str())
        .or(at(error, "msg").as_str())
        .map_or_else(|| error.to_string(), str::to_owned);
    Some(format_error_text(&text))
}

fn format_error_text(text: &str) -> String {
    if text.starts_with("ERROR:") {
        text.to_owned()
    } else {
        format!("ERROR: {text}")
    }
}

/// Print answer code blocks, not code that ran as a tool during the turn.
fn code_output(value: &Value, code: u8) -> Output {
    if let Some(error) = formatted_error(value) {
        return Output {
            stderr: format!("{error}\n"),
            code: 1,
            ..Output::default()
        };
    }
    let blocks = at(value, "content")
        .as_array()
        .into_iter()
        .flatten()
        .filter(|block| at(block, "type") == "code")
        .filter_map(|block| at(block, "text").as_str())
        .collect::<Vec<_>>();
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
    fn code_output_uses_answer_blocks_and_keeps_prose_off_stdout() {
        let output = code_output(
            &json!({"content":[
                {"type":"markdown","markdown":"Explanation"},
                {"type":"code","text":"first()"},
                {"type":"code","text":"second()"}
            ]}),
            0,
        );
        assert_eq!(output.stdout, "first()\n\nsecond()\n");
        assert!(output.stderr.is_empty());
        assert_eq!(output.code, 0);

        let prose = code_output(&json!({"content":[{"type":"text","text":"No code"}]}), 0);
        assert!(prose.stdout.is_empty());
        assert_eq!(
            prose.stderr,
            "Error: --code expects at least one code content block; got prose only.\n"
        );
        assert_eq!(prose.code, 1);

        let error = code_output(&json!({"error":"Provider stopped."}), 1);
        assert!(error.stdout.is_empty());
        assert_eq!(error.stderr, "ERROR: Provider stopped.\n");
        assert_eq!(
            formatted_error(&json!({"error":{"message":"ERROR: Stopped."}})).as_deref(),
            Some("ERROR: Stopped.")
        );
        assert_eq!(error.code, 1);
    }
}
