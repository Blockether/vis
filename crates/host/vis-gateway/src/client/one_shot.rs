use super::*;
use std::io::Write as _;
use vis_codec::sse::{Decoder, Item};

pub(super) fn execute(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    if [
        "json-schema",
        "full-trace-json-stream",
        "full-trace-stream",
        "toggles",
        "trajectory",
        "reasoning-effort",
    ]
    .iter()
    .any(|key| args.values.contains_key(key))
    {
        return Ok(Output::unimplemented());
    }
    let mut endpoint = attached(globals, args)?;
    let mut registration = json!({"kind":"cli-client"});
    if endpoint.local_pid.is_some() {
        registration["pid"] = json!(process::id());
    }
    let lease = endpoint.request(Method::POST, "/v1/clients", Some(registration))?;
    let id = lease["client_id"]
        .as_str()
        .filter(|s| is_uuid(s))
        .ok_or_else(|| argument("The gateway did not return a client ID."))?;
    endpoint.lease = Some(id.into());
    let result = execute_session(&endpoint, globals, args);
    endpoint.lease = None;
    let _ = endpoint.request(Method::DELETE, &format!("/v1/clients/{id}"), None);
    result
}

fn execute_session(endpoint: &Endpoint, globals: &Globals, args: &Arguments) -> io::Result<Output> {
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
    let sid = session["id"]
        .as_str()
        .filter(|s| is_uuid(s))
        .ok_or_else(|| argument("The gateway did not return a session ID."))?;
    let route = format!("/v1/sessions/{sid}");
    let result = run(endpoint, sid, &route, args);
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

fn run(endpoint: &Endpoint, sid: &str, route: &str, args: &Arguments) -> io::Result<Output> {
    let seq = endpoint.request(Method::GET, &format!("{route}/seq"), None)?;
    let cursor = seq["seq"].as_u64().unwrap_or_default();
    let submit = req(
        endpoint,
        Method::POST,
        &format!("{route}/turns"),
        Some(json!({"request": args.value("prompt")})),
    )?;
    let tid = submit["turn_id"]
        .as_str()
        .filter(|id| is_uuid(id))
        .ok_or_else(|| argument("The gateway did not return a turn ID."))?;
    let events = format!("/v1/events?sids={sid}:{cursor}&app_patches=elided&app_opens=summary");
    let plain = !args.flag("json") && !args.flag("code");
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
                    if value["turn_id"] != tid {
                        continue;
                    }
                    match frame.event.as_str() {
                        "turn.completed" | "turn.failed" | "turn.cancelled" => {
                            return Ok(Some(value));
                        }
                        "content.block.delta" if plain && value["field"] == "markdown" => {
                            if let Some(text) = value["text"].as_str() {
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
    let mut value = if let Some(terminal) = terminal {
        if plain {
            terminal
        } else {
            req(endpoint, Method::GET, &format!("{route}/turns/{tid}"), None)?
        }
    } else {
        req(endpoint, Method::GET, &format!("{route}/turns/{tid}"), None)?
    };
    let status = value["status"].as_str().unwrap_or("");
    let code = u8::from(!matches!(status, "completed" | "done"));
    let text = if args.flag("json") {
        value["session_id"] = sid.into();
        value.to_string()
    } else if args.flag("code") {
        return Ok(code_output(&value, code));
    } else if let Some(error) = formatted_error(&value) {
        error
    } else if streamed {
        String::new()
    } else {
        value["content"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|block| {
                block["markdown"].as_str().or_else(|| {
                    if block["type"] == "text" {
                        block["text"].as_str()
                    } else {
                        None
                    }
                })
            })
            .collect::<Vec<_>>()
            .join("\n\n")
    };
    Ok(Output {
        stdout: format!("{text}\n"),
        code,
        ..Output::default()
    })
}

fn formatted_error(value: &Value) -> Option<String> {
    let error = value.get("error").filter(|error| !error.is_null())?;
    let text = error
        .as_str()
        .or(error["message"].as_str())
        .or(error["msg"].as_str())
        .map_or_else(|| error.to_string(), str::to_owned);
    Some(if text.starts_with("ERROR:") {
        text
    } else {
        format!("ERROR: {text}")
    })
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
    let blocks = value["content"]
        .as_array()
        .into_iter()
        .flatten()
        .filter(|block| block["type"] == "code")
        .filter_map(|block| block["text"].as_str())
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
