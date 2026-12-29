use super::{Endpoint, argument, escaped, read, wire};
use hyper::{Method, body::Bytes};
use serde::Serialize;
use std::{
    fs,
    io::{self, Read},
    time::{Duration, Instant},
};
use vis_cli::{Arguments, Name, Output, Speech};
use vis_contract::{
    decisions::DecisionModels,
    voice::{SpeechJob, SpeechModelStatus, SpeechVoices, VoiceModel},
};

/// Text to speak.
#[derive(Serialize)]
struct Words<'a> {
    text: Option<&'a str>,
    voice: Option<&'a str>,
}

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

pub(super) fn decisions_status(endpoint: &Endpoint) -> io::Result<Output> {
    let DecisionModels { models } = endpoint.get("/v1/decisions/models")?;
    let mut out = String::new();
    for model in models {
        let state = if model.installed {
            "installed"
        } else {
            "not installed"
        };
        let line = format!("{}@{}: {state}\n", model.model_ref, model.revision);
        out.push_str(&line);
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

/// A speech model of this program.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Engine {
    Gigaam,
    Pokka,
}

impl Engine {
    /// The option that picks the model.
    const fn option(self) -> Name {
        match self {
            Self::Gigaam => Name::Gigaam,
            Self::Pokka => Name::Pokka,
        }
    }

    fn path(self, license_accepted: bool) -> String {
        let (area, engine) = match self {
            Self::Gigaam => ("voice", GIGAAM),
            Self::Pokka => ("speech", POKKA),
        };
        model_path(area, engine, None, license_accepted)
    }
}

const GIGAAM: &str = "gigaam-local";
const POKKA: &str = "pokka-local";

fn download_models(endpoint: &Endpoint, args: &Arguments) -> io::Result<Output> {
    use std::fmt::Write;
    let all = [Engine::Gigaam, Engine::Pokka];
    let is_explicit = all.iter().any(|engine| args.flag(engine.option()));
    let is_wanted =
        |engine: &Engine| !is_explicit || args.flag(Name::All) || args.flag(engine.option());
    let accepted = args.flag(Name::AcceptLicense);
    let mut out = String::new();
    for engine in all.into_iter().filter(is_wanted) {
        download(endpoint, &engine.path(accepted), accepted)?;
        let label = match engine {
            Engine::Gigaam => "GigaAM ASR model",
            Engine::Pokka => "Pokka voice model",
        };
        let _ = writeln!(out, "{label}...\n  ready");
    }
    Ok(Output::stdout(out))
}

fn model_states(endpoint: &Endpoint) -> io::Result<Output> {
    use std::fmt::Write;
    let mut out = String::new();
    for engine in [Engine::Gigaam, Engine::Pokka] {
        // A gateway that refuses one model reads as unavailable; a gateway
        // that does not answer is an error, as in Vis.
        let model = match endpoint.get::<VoiceModel>(&engine.path(false)) {
            Ok(model) => Some(model),
            Err(error) if error.kind() == io::ErrorKind::Other => None,
            Err(error) => return Err(error),
        };
        let state = model
            .as_ref()
            .map_or(SpeechModelStatus::Unavailable, |model| model.status);
        let state = state.wire();
        match engine {
            Engine::Gigaam => {
                let _ = writeln!(out, "GigaAM ASR model: {state}");
            }
            Engine::Pokka => {
                let progress = model.as_ref().and_then(|model| model.progress);
                let suffix = progress.map_or_else(String::new, |n| format!(" {n}%"));
                let _ = writeln!(out, "Speech (pokka): {state}{suffix}");
                if let Some(error) = model.as_ref().and_then(|model| model.error.value()) {
                    let _ = writeln!(out, "  {error}");
                }
            }
        }
    }
    Ok(Output::stdout(out))
}

pub(super) fn execute(
    endpoint: &Endpoint,
    command: Speech,
    args: &Arguments,
) -> io::Result<Output> {
    match command {
        Speech::ModelStatus => model_states(endpoint),
        Speech::ModelDownload => download_models(endpoint, args),
        Speech::Voices => {
            use std::fmt::Write;
            let mut out = String::new();
            let SpeechVoices { voices, .. } =
                endpoint.get("/v1/speech/voices?engine=pokka-local")?;
            out.push_str("pokka\n");
            if voices.is_empty() {
                out.push_str("  (none)\n");
            }
            for voice in voices {
                let lang = voice.language.map(|lang| format!(" [{lang}]"));
                let _ = writeln!(
                    out,
                    "  {}{}  {}",
                    voice.id,
                    lang.unwrap_or_default(),
                    voice.label
                );
            }
            out.push('\n');
            Ok(Output::stdout(out))
        }
        Speech::Transcribe => {
            let (_, response) = request(
                endpoint,
                Method::POST,
                "/v1/voice",
                Some(("audio/wav", wav_upload(args.value(Name::File))?)),
            )?;
            let text = finished(endpoint, "voice", &response)?.text;
            Ok(Output::stdout(format!(
                "{}\n",
                text.unwrap_or_default().trim()
            )))
        }
        Speech::Say => {
            let engine = "pokka-local";
            let body = wire(&Words {
                text: args.value(Name::Text),
                voice: args.value(Name::Voice),
            });
            let (media, response) = request(
                endpoint,
                Method::POST,
                &format!("/v1/speech?engine={engine}"),
                Some(("application/json", body)),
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
            let path = if let Some(path) = args.value(Name::Out) {
                std::path::absolute(path)?
            } else {
                let mut nonce = [0; 8];
                getrandom::fill(&mut nonce)
                    .map_err(|_| io::Error::other("Cannot generate a WAV file name"))?;
                std::env::temp_dir()
                    .join(format!("vis-speech-{:016x}.wav", u64::from_ne_bytes(nonce)))
            };
            if args.value(Name::Out).is_some() {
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
    }
}

#[cfg(test)]
mod tests {
    use super::model_path;

    #[test]
    fn only_the_accept_flag_accepts_the_terms() {
        assert_eq!(
            model_path("speech", "pokka-local", None, false),
            "/v1/speech/model?engine=pokka-local"
        );
        // A voice name must not add the flag.
        assert_eq!(
            model_path(
                "speech",
                "pokka-local",
                Some("ryan&is_license_accepted=true"),
                false
            ),
            "/v1/speech/model?engine=pokka-local&voice_id=ryan%26is_license_accepted%3Dtrue"
        );
        assert_eq!(
            model_path("speech", "pokka-local", None, true),
            "/v1/speech/model?engine=pokka-local&is_license_accepted=true"
        );
    }
}
