use super::{Endpoint, argument, escaped, read};
use hyper::{Method, body::Bytes};
use serde::de::IgnoredAny;
use serde_json::json;
use std::{
    fs,
    io::{self, Read},
    time::{Duration, Instant},
};
use vis_cli::{Arguments, Output};
use vis_contract::{
    gateway::DecisionModels,
    voice::{ImportedVoice, SpeechJob, SpeechModelStatus, SpeechVoices, VoiceModel},
};

const MEDIA_LIMIT: usize = 64 * 1024 * 1024;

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

fn request(
    endpoint: &Endpoint,
    method: Method,
    path: &str,
    body: Option<(&'static str, Bytes)>,
) -> io::Result<(Option<String>, Bytes)> {
    let reply = endpoint.exchange(
        method,
        path,
        body,
        Duration::from_secs(120),
        MEDIA_LIMIT,
        "application/json, audio/wav",
    )?;
    Ok((reply.media.clone(), reply.accepted()?))
}

/// Read a state each 300 ms until `end` gives a result.
fn poll<T, R>(
    read: impl Fn() -> io::Result<T>,
    end: impl Fn(T) -> Option<io::Result<R>>,
) -> io::Result<R> {
    let until = Instant::now() + Duration::from_secs(3600);
    loop {
        if let Some(result) = end(read()?) {
            return result;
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

/// Wait for the end of the job in `response`.
fn finished(endpoint: &Endpoint, area: &str, response: &[u8]) -> io::Result<SpeechJob> {
    let SpeechJob { id, .. } = read(response)?;
    let path = format!("/v1/{area}/jobs/{}", escaped(&id));
    poll(
        || endpoint.get(&path),
        |job: SpeechJob| match &job.error {
            Some(error) => Some(Err(io::Error::other(error.clone()))),
            None => job.is_done.then_some(Ok(job)),
        },
    )
}

fn decisions_status(endpoint: &Endpoint) -> io::Result<Output> {
    use std::fmt::Write;
    let DecisionModels { models } = endpoint.get("/v1/decisions/models")?;
    let mut out = String::new();
    for model in models {
        let state = if model.installed {
            "installed"
        } else {
            "not installed"
        };
        let _ = writeln!(out, "{}@{}: {state}", model.model_ref, model.revision);
    }
    Ok(Output::stdout(out))
}

/// The model path of one engine. `license_accepted` is only ever what the person asked
/// for with `--accept-license`: naming a model never accepts its terms.
fn model_path(area: &str, engine: &str, voice: Option<&str>, license_accepted: bool) -> String {
    let mut path = format!("/v1/{area}/model?engine={engine}");
    if let Some(voice) = voice {
        path.push_str(&format!("&voice_id={}", escaped(voice)));
    }
    if license_accepted {
        path.push_str("&is_license_accepted=true");
    }
    path
}

/// Start the download of a model and wait until it is ready.
fn download(endpoint: &Endpoint, path: &str, accepted: bool) -> io::Result<()> {
    let model: VoiceModel = endpoint.request(Method::POST, path, None)?;
    if let Some(error) = model.error.value() {
        let hint = if accepted || model.licenses.is_none() {
            ""
        } else {
            " Pass --accept-license to accept them."
        };
        return Err(io::Error::other(format!("{error}{hint}")));
    }
    poll(
        || endpoint.get(path),
        |model: VoiceModel| match (model.error.value(), model.status) {
            (Some(error), _) => Some(Err(io::Error::other(error.clone()))),
            (None, SpeechModelStatus::Downloading) => None,
            (None, SpeechModelStatus::Ready) => Some(Ok(())),
            (
                None,
                SpeechModelStatus::Absent
                | SpeechModelStatus::Failed
                | SpeechModelStatus::Unavailable,
            ) => Some(Err(io::Error::other("The model is not ready"))),
        },
    )
}

fn models(endpoint: &Endpoint, args: &Arguments, prepare: bool) -> io::Result<Output> {
    let options = [
        ("gigaam", "voice", "gigaam-local"),
        ("zonos", "speech", "zonos3-local"),
    ];
    let explicit = prepare && options.iter().any(|(flag, _, _)| args.flag(flag));
    use std::fmt::Write;
    let mut out = String::new();
    for (flag, area, engine) in &options {
        if explicit && !args.flag("all") && !args.flag(flag) {
            continue;
        }
        let accepted = prepare && args.flag("accept-license");
        let path = model_path(area, engine, None, accepted);
        if prepare {
            download(endpoint, &path, accepted)?;
            let label = match *flag {
                "gigaam" => "GigaAM ASR model",
                _ => "ZONOS3-Mini voice cloning model",
            };
            let _ = writeln!(out, "{label}...\n  ready");
        } else {
            // A gateway that refuses one model reads as unavailable; a gateway
            // that does not answer is an error, as in Vis.
            let model = match endpoint.get(&path) {
                Ok(model) => model,
                Err(error) if error.kind() == io::ErrorKind::Other => {
                    VoiceModel::new(SpeechModelStatus::Unavailable, (*engine).into())
                }
                Err(error) => return Err(error),
            };
            let state = model.status.wire();
            if *flag == "gigaam" {
                let _ = writeln!(out, "GigaAM ASR model: {state}");
            } else {
                let progress = model.progress.map(|n| format!(" {n}%"));
                let suffix = progress.unwrap_or_default();
                let _ = writeln!(out, "Speech ({flag}): {state}{suffix}");
                if let Some(error) = model.error.value() {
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
            let SpeechVoices { voices, .. } =
                endpoint.get(&format!("/v1/speech/voices?{clone}"))?;
            let _ = writeln!(out, "zonos");
            if voices.is_empty() {
                let _ = writeln!(out, "  (none)");
            }
            for voice in voices {
                let lang = voice.language.map(|lang| format!(" [{lang}]"));
                let imported = if voice.is_imported == Some(true) {
                    " (imported)"
                } else {
                    ""
                };
                let _ = writeln!(
                    out,
                    "  {}{}{imported}  {}",
                    voice.id,
                    lang.unwrap_or_default(),
                    voice.label
                );
            }
            out.push('\n');
            Ok(Output::stdout(out))
        }
        ["speech", "import"] => {
            let file = args
                .value("file")
                .ok_or_else(|| argument("Specify a WAV file"))?;
            let name = args.value("name").unwrap_or(file);
            let mut path = format!("/v1/speech/voices?{clone}&name={}", escaped(name));
            for key in ["lang", "text"] {
                if let Some(value) = args.value(key) {
                    path.push_str(&format!("&{key}={}", escaped(value)));
                }
            }
            let (_, response) = request(
                endpoint,
                Method::POST,
                &path,
                Some(("audio/wav", wav_upload(Some(file))?)),
            )?;
            let ImportedVoice { voice } = read(&response)?;
            Ok(Output::stdout(format!("imported {}\n", voice.id)))
        }
        ["speech", "forget"] => {
            let id = args
                .value("name")
                .ok_or_else(|| argument("Specify an imported voice"))?;
            let path = format!("/v1/speech/voices/{}?{clone}", escaped(id));
            endpoint.request::<IgnoredAny>(Method::DELETE, &path, None)?;
            Ok(Output::stdout(format!("forgot {id}\n")))
        }
        ["speech", "transcribe"] => {
            let (_, response) = request(
                endpoint,
                Method::POST,
                "/v1/voice",
                Some(("audio/wav", wav_upload(args.value("file"))?)),
            )?;
            let text = finished(endpoint, "voice", &response)?.text;
            Ok(Output::stdout(format!(
                "{}\n",
                text.unwrap_or_default().trim()
            )))
        }
        ["speech", "say"] => {
            let engine = "zonos3-local";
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
                let job = finished(endpoint, "speech", &response)?;
                let path = format!("/v1/speech/jobs/{}/audio", escaped(&job.id));
                request(endpoint, Method::GET, &path, None)?.1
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
    fn only_the_accept_flag_accepts_the_terms() {
        assert_eq!(
            model_path("speech", "zonos3-local", None, false),
            "/v1/speech/model?engine=zonos3-local"
        );
        // A voice name must not add the flag.
        assert_eq!(
            model_path(
                "speech",
                "zonos3-local",
                Some("ryan&is_license_accepted=true"),
                false
            ),
            "/v1/speech/model?engine=zonos3-local&voice_id=ryan%26is_license_accepted%3Dtrue"
        );
        assert_eq!(
            model_path("speech", "zonos3-local", None, true),
            "/v1/speech/model?engine=zonos3-local&is_license_accepted=true"
        );
    }
}
