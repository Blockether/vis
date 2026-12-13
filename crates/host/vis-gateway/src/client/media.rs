use super::{Endpoint, Reply, argument, http_error};
use hyper::{Method, body::Bytes};
use serde_json::{Value, json};
use std::{
    fs,
    io::{self, Read},
    time::{Duration, Instant},
};
use vis_cli::{Arguments, Output};

const MEDIA_LIMIT: usize = 64 * 1024 * 1024;

fn encode(value: &str) -> String {
    use std::fmt::Write;
    let mut out = String::new();
    for value in value.bytes() {
        if value.is_ascii_alphanumeric() || matches!(value, b'-' | b'.' | b'_' | b'~') {
            out.push(char::from(value));
        } else {
            let _ = write!(out, "%{value:02X}");
        }
    }
    out
}

fn wav_upload(file: Option<&str>) -> io::Result<Bytes> {
    let mut bytes = Vec::new();
    fs::File::open(file.ok_or_else(|| argument("Specify a WAV file"))?)?
        .take(MEDIA_LIMIT as u64 + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() > MEDIA_LIMIT {
        return Err(argument("Audio exceeds the upload limit"));
    }
    Ok(Bytes::from(bytes))
}

fn parse(bytes: &[u8]) -> io::Result<Value> {
    serde_json::from_slice(bytes).map_err(io::Error::other)
}

fn request(
    endpoint: &Endpoint,
    method: Method,
    path: &str,
    body: Option<(&'static str, Bytes)>,
) -> io::Result<(Option<String>, Bytes)> {
    let Reply {
        status,
        media,
        body: bytes,
    } = endpoint.exchange(
        method,
        path,
        body,
        Duration::from_secs(120),
        MEDIA_LIMIT,
        "application/json, audio/wav",
    )?;
    if !status.is_success() {
        return Err(http_error(status, &parse(&bytes).unwrap_or_default()));
    }
    Ok((media, bytes))
}

fn poll(
    read: impl Fn() -> io::Result<Value>,
    complete: impl Fn(&Value) -> bool,
) -> io::Result<Value> {
    let until = Instant::now() + Duration::from_secs(3600);
    loop {
        let row = read()?;
        if let Some(error) = row["error"].as_str() {
            return Err(io::Error::other(error));
        }
        if complete(&row) {
            return Ok(row);
        }
        if Instant::now() >= until {
            return Err(io::Error::new(
                io::ErrorKind::TimedOut,
                "Model work timed out",
            ));
        }
        std::thread::sleep(Duration::from_millis(300));
    }
}

fn batch(endpoint: &Endpoint, area: &str, response: &[u8]) -> io::Result<Value> {
    let row = parse(response)?;
    let id = row["id"]
        .as_str()
        .ok_or_else(|| io::Error::other("Missing speech job ID"))?;
    let path = format!("/v1/{area}/jobs/{}", encode(id));
    poll(
        || endpoint.request(Method::GET, &path, None),
        |row| row["is_done"] == true,
    )
}

fn decisions_status(endpoint: &Endpoint) -> io::Result<Output> {
    use std::fmt::Write;
    let rows = endpoint.request(Method::GET, "/v1/decisions/models", None)?;
    let mut out = String::new();
    for row in rows["models"].as_array().into_iter().flatten() {
        let (Some(model), Some(revision)) = (row["model_ref"].as_str(), row["revision"].as_str())
        else {
            continue;
        };
        let state = |v: &Value| {
            if *v == true {
                "installed"
            } else {
                "not installed"
            }
        };
        let _ = writeln!(out, "{model}@{revision}: {}", state(&row["installed"]));
        if let Some(int8) = row["variants"].get("int8") {
            let _ = writeln!(
                out,
                "{model}@{revision} (int8): {}",
                state(&int8["installed"])
            );
        }
    }
    Ok(Output::stdout(out))
}

/// The model path of one engine. `license_accepted` is only ever what the person asked
/// for with `--accept-license`: naming a model never accepts its terms.
fn model_path(area: &str, engine: &str, voice: Option<&str>, license_accepted: bool) -> String {
    let mut path = format!("/v1/{area}/model?engine={engine}");
    if let Some(voice) = voice {
        path.push_str(&format!("&voice_id={}", encode(voice)));
    }
    if license_accepted {
        path.push_str("&is_license_accepted=true");
    }
    path
}

fn models(endpoint: &Endpoint, args: &Arguments, prepare: bool) -> io::Result<Output> {
    let options = [
        ("gigaam", "voice", "gigaam-local"),
        ("supertonic", "speech", "supertonic-local"),
        ("zonos", "speech", "zonos3-local"),
    ];
    let explicit = prepare && options.iter().any(|(flag, _, _)| args.flag(flag));
    use std::fmt::Write;
    let mut out = String::new();
    for (index, (flag, area, engine)) in options.iter().enumerate() {
        if !(prepare && args.flag(flag) || ((!explicit || args.flag("all")) && index < 2)) {
            continue;
        }
        let accepted = prepare && args.flag("accept-license");
        let path = model_path(area, engine, None, accepted);
        if prepare {
            let row = endpoint.request(Method::POST, &path, None)?;
            if let Some(error) = row["error"].as_str() {
                // The gateway refuses an opt-in download until someone accepts its terms.
                let hint = if accepted || row.get("licenses").is_none() {
                    ""
                } else {
                    " Pass --accept-license to accept them."
                };
                return Err(io::Error::other(format!("{error}{hint}")));
            }
            let end = poll(
                || endpoint.request(Method::GET, &path, None),
                |row| row["status"] != "downloading",
            )?;
            if end["status"] != "ready" {
                return Err(io::Error::other("The model is not ready"));
            }
            let label = match *flag {
                "gigaam" => "GigaAM ASR model",
                "supertonic" => "Supertonic speech voice",
                _ => "ZONOS3-Mini voice cloning model",
            };
            let _ = writeln!(out, "{label}...\n  ready");
        } else {
            // A gateway that refuses one model reads as unavailable; a gateway
            // that does not answer is an error, as in Vis.
            let row = match endpoint.request(Method::GET, &path, None) {
                Ok(row) => row,
                Err(error) if error.kind() == io::ErrorKind::Other => Value::Null,
                Err(error) => return Err(error),
            };
            let state = row["status"].as_str().unwrap_or("unavailable");
            if *flag == "gigaam" {
                let _ = writeln!(out, "GigaAM ASR model: {state}");
            } else {
                let suffix = row["progress"]
                    .as_u64()
                    .map(|n| format!(" {n}%"))
                    .unwrap_or_default();
                let _ = writeln!(out, "Speech ({flag}): {state}{suffix}");
                if let Some(error) = row["error"].as_str() {
                    let _ = writeln!(out, "  {error}");
                }
            }
        }
    }
    Ok(Output::stdout(out))
}

pub(super) fn execute(endpoint: &Endpoint, path: &[&str], args: &Arguments) -> io::Result<Output> {
    let clone = "engine=zonos3-local";
    match path {
        ["decisions", "models", "status"] => decisions_status(endpoint),
        ["speech", "models", command] => models(endpoint, args, *command == "download"),
        ["speech", "voices"] => {
            use std::fmt::Write;
            let mut out = String::new();
            for (family, id) in [
                ("supertonic", "supertonic-local"),
                ("zonos", "zonos3-local"),
            ] {
                let row = endpoint.request(
                    Method::GET,
                    &format!("/v1/speech/voices?engine={id}"),
                    None,
                )?;
                let _ = writeln!(out, "{family}");
                if let Some(voices) = row["voices"].as_array().filter(|v| !v.is_empty()) {
                    for voice in voices {
                        let lang = voice["language"]
                            .as_str()
                            .map(|lang| format!(" [{lang}]"))
                            .unwrap_or_default();
                        let imported = if voice["is_imported"] == true {
                            " (imported)"
                        } else {
                            ""
                        };
                        let _ = writeln!(
                            out,
                            "  {}{lang}{imported}  {}",
                            voice["id"].as_str().unwrap_or_default(),
                            voice["label"].as_str().unwrap_or_default()
                        );
                    }
                } else {
                    let _ = writeln!(out, "  (none)");
                }
                out.push('\n');
            }
            Ok(Output::stdout(out))
        }
        ["speech", "import"] => {
            let file = args
                .value("file")
                .ok_or_else(|| argument("Specify a WAV file"))?;
            let name = args.value("name").unwrap_or(file);
            let mut path = format!("/v1/speech/voices?{clone}&name={}", encode(name));
            for key in ["lang", "text"] {
                if let Some(value) = args.value(key) {
                    path.push_str(&format!("&{key}={}", encode(value)));
                }
            }
            let (_, response) = request(
                endpoint,
                Method::POST,
                &path,
                Some(("audio/wav", wav_upload(Some(file))?)),
            )?;
            let row = parse(&response)?;
            Ok(Output::stdout(format!(
                "imported {}\n",
                row["voice"]["id"].as_str().unwrap_or_default()
            )))
        }
        ["speech", "forget"] => {
            let id = args
                .value("name")
                .ok_or_else(|| argument("Specify an imported voice"))?;
            let path = format!("/v1/speech/voices/{}?{clone}", encode(id));
            endpoint.request(Method::DELETE, &path, None)?;
            Ok(Output::stdout(format!("forgot {id}\n")))
        }
        ["speech", "transcribe"] => {
            let (_, response) = request(
                endpoint,
                Method::POST,
                "/v1/voice",
                Some(("audio/wav", wav_upload(args.value("file"))?)),
            )?;
            let done = batch(endpoint, "voice", &response)?;
            Ok(Output::stdout(format!(
                "{}\n",
                done["text"].as_str().unwrap_or_default().trim()
            )))
        }
        ["speech", "say"] => {
            let engine = if args.flag("zonos") {
                "zonos3-local"
            } else {
                "supertonic-local"
            };
            let body = json!({"text":args.value("text"), "voice":args.value("voice")});
            let (media, response) = request(
                endpoint,
                Method::POST,
                &format!("/v1/speech?engine={engine}"),
                Some(("application/json", Bytes::from(body.to_string()))),
            )?;
            let bytes = if media
                .as_deref()
                .is_some_and(|media| media.starts_with("audio/"))
            {
                response
            } else {
                let row = batch(endpoint, "speech", &response)?;
                let id = row["id"]
                    .as_str()
                    .ok_or_else(|| io::Error::other("Missing speech job ID"))?;
                request(
                    endpoint,
                    Method::GET,
                    &format!("/v1/speech/jobs/{}/audio", encode(id)),
                    None,
                )?
                .1
            };
            let path = if let Some(path) = args.value("out") {
                std::path::absolute(path)?
            } else {
                let mut nonce = [0; 8];
                getrandom::fill(&mut nonce)
                    .map_err(|_| io::Error::other("Cannot generate a WAV file name"))?;
                std::env::temp_dir()
                    .join(format!("vis-speech-{:016x}.wav", u64::from_ne_bytes(nonce)))
            };
            if args.value("out").is_some() {
                fs::write(&path, bytes)?;
            } else {
                use std::io::Write;
                fs::OpenOptions::new()
                    .write(true)
                    .create_new(true)
                    .open(&path)?
                    .write_all(&bytes)?;
            }
            Ok(Output::stdout(format!("spoke to {}\n", path.display())))
        }
        _ => Ok(Output::unimplemented()),
    }
}

#[cfg(test)]
mod tests {
    use super::model_path;

    #[test]
    fn selecting_a_voice_does_not_accept_its_license() {
        assert_eq!(
            model_path(
                "speech",
                "supertonic-local",
                Some("ryan&is_license_accepted=true"),
                false
            ),
            "/v1/speech/model?engine=supertonic-local&voice_id=ryan%26is_license_accepted%3Dtrue"
        );
    }

    #[test]
    fn only_the_accept_flag_accepts_the_terms() {
        assert_eq!(
            model_path("speech", "supertonic-local", None, false),
            "/v1/speech/model?engine=supertonic-local"
        );
        assert_eq!(
            model_path("speech", "supertonic-local", None, true),
            "/v1/speech/model?engine=supertonic-local&is_license_accepted=true"
        );
    }
}
