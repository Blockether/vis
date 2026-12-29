use super::{Endpoint, argument};
use hyper::{Method, body::Bytes};
use serde::Serialize;
use serde_json::{Value, json};
use std::{
    fs::File,
    io::{self, Read},
    time::Duration,
};
use vis_cli::{Arguments, Output};
use vis_contract::base64::base64_encode;

// The SystemOne limit applies to JSON, including base64 and its padding.
const REQUEST_LIMIT: usize = 8 * 1024 * 1024;
const IMAGE_LIMIT: usize = 4;

fn oversized() -> io::Error {
    argument("The decision request exceeds 8 MiB after encoding")
}

fn parse_json(flag: &str, value: &str) -> io::Result<Value> {
    serde_json::from_str(value).map_err(|error| argument(&format!("--{flag}: {error}")))
}

fn data_url(path: &str, audio: bool, remaining: &mut usize) -> io::Result<String> {
    let mut bytes = Vec::new();
    let limit = u64::try_from(*remaining)
        .map_err(|_| oversized())?
        .saturating_add(1);
    File::open(path)
        .and_then(|file| file.take(limit).read_to_end(&mut bytes))
        .map_err(|error| io::Error::new(error.kind(), format!("{path}: {error}")))?;
    *remaining = remaining.checked_sub(bytes.len()).ok_or_else(oversized)?;
    let mime = if audio {
        if !bytes.starts_with(b"RIFF") || bytes.get(8..12) != Some(b"WAVE") {
            return Err(argument(&format!("{path}: expected a WAV file")));
        }
        "audio/wav"
    } else if bytes.starts_with(b"\x89PNG\r\n\x1a\n") {
        "image/png"
    } else if bytes.starts_with(b"\xff\xd8\xff") {
        "image/jpeg"
    } else {
        return Err(argument(&format!("{path}: expected a PNG or JPEG file")));
    };
    Ok(format!("data:{mime};base64,{}", base64_encode(&bytes)))
}

fn request_state(args: &Arguments, has_media: bool) -> io::Result<Value> {
    let state = match (args.value("state"), args.value("state-json")) {
        (Some(_), Some(_)) => return Err(argument("Use --state or --state-json, not both")),
        (Some(text), None) => json!(text),
        (None, Some(value)) => parse_json("state-json", value)?,
        (None, None) => Value::Null,
    };
    match state {
        Value::Null if !has_media => {
            return Err(argument("Pass --state or --state-json for text inference"));
        }
        Value::Bool(_) | Value::Number(_) => {
            return Err(argument(
                "--state-json needs a JSON string, array, object or null",
            ));
        }
        Value::String(_) | Value::Array(_) | Value::Object(_) | Value::Null => {}
    }
    Ok(state)
}

/// The body of `/v1/systemone`.
#[derive(Serialize)]
struct Request<'a> {
    state: Value,
    model: &'a str,
    #[serde(flatten)]
    ask: Ask<'a>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    files: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    images: Vec<String>,
}

/// One task, or named questions.
#[derive(Default, Serialize)]
struct Ask<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    task: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    criteria: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    questions: Option<Value>,
}

impl<'a> Ask<'a> {
    fn read(args: &'a Arguments) -> io::Result<Self> {
        let criteria = args.value("criteria");
        match (args.value("task"), args.value("questions")) {
            (Some(task), None) => Ok(Self {
                task: Some(task),
                criteria: criteria
                    .map(|criteria| parse_json("criteria", criteria))
                    .transpose()?,
                ..Self::default()
            }),
            (None, Some(questions)) if criteria.is_none() => {
                let questions = parse_json("questions", questions)?;
                if !questions.is_object() {
                    return Err(argument("--questions needs a JSON object"));
                }
                Ok(Self {
                    questions: Some(questions),
                    ..Self::default()
                })
            }
            _ => Err(argument(
                "Use --task with optional --criteria, or --questions alone",
            )),
        }
    }
}

pub(super) fn body(args: &Arguments) -> io::Result<Bytes> {
    let images = args.repeated("image");
    let audio = args.value("audio");
    if images.len() > IMAGE_LIMIT {
        return Err(argument("Use at most four --image flags"));
    }
    if audio.is_some() && !images.is_empty() {
        return Err(argument("Use --audio or --image, not both"));
    }
    let has_media = audio.is_some() || !images.is_empty();
    let state = request_state(args, has_media)?;
    let model = args
        .value("model")
        .unwrap_or(if has_media { "d1-omni-600M" } else { "d3-edge" });
    if audio.is_some() && model == "d3-edge" {
        return Err(argument(
            "Use d1-omni-600M for WAV; d3-edge does not accept audio",
        ));
    }
    let ask = Ask::read(args)?;
    let mut remaining = REQUEST_LIMIT / 4 * 3;
    let mut url = |path: &str, is_audio| data_url(path, is_audio, &mut remaining);
    let files = audio.map(|path| url(path, true));
    let files = files.into_iter().collect::<io::Result<_>>()?;
    let images = images.iter().map(|path| url(path, false));
    let images = images.collect::<io::Result<_>>()?;
    let body = json!(Request {
        state,
        model,
        ask,
        files,
        images,
    });
    let body = body.to_string();
    if body.len() > REQUEST_LIMIT {
        return Err(oversized());
    }
    Ok(Bytes::from(body))
}

pub(super) fn execute(endpoint: &Endpoint, body: Bytes) -> io::Result<Output> {
    let reply = endpoint.raw_request(
        Method::POST,
        "/v1/systemone",
        Some(("application/json", body)),
        Duration::from_secs(120),
        2_000_000,
    )?;
    let answer: Value = serde_json::from_slice(&reply)
        .map_err(|_| io::Error::other("The gateway did not return JSON."))?;
    Ok(Output::stdout(format!("{answer}\n")))
}
