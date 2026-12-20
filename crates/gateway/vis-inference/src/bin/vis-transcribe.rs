use serde_json::{Value, json};
use std::{env, ffi::OsString, path::Path, process::ExitCode};
use vis_inference::Transcriber;

const USAGE: &str = "Usage:
  vis-transcribe install --models-dir DIR
  vis-transcribe transcribe --models-dir DIR --input recording.wav";

fn main() -> ExitCode {
    match run(&env::args_os().skip(1).collect::<Vec<_>>()) {
        Ok(()) => ExitCode::SUCCESS,
        Err(err) => {
            eprintln!("{err}");
            ExitCode::FAILURE
        }
    }
}

fn run(args: &[OsString]) -> Result<(), String> {
    let Some((command, options)) = args.split_first() else {
        return Err(USAGE.into());
    };
    let mut models_dir = None;
    let mut input = None;
    for pair in options.chunks(2) {
        let [flag, path] = pair else {
            return Err(USAGE.into());
        };
        if path.is_empty() || path.as_encoded_bytes().starts_with(b"--") {
            return Err(USAGE.into());
        }
        match flag.to_str() {
            Some("--models-dir") if models_dir.is_none() => models_dir = Some(Path::new(path)),
            Some("--input") if input.is_none() => input = Some(Path::new(path)),
            _ => return Err(USAGE.into()),
        }
    }
    let dir = models_dir.ok_or(USAGE)?;
    match (command.to_str(), input) {
        (Some("install"), None) => Transcriber::install(dir),
        (Some("transcribe"), Some(path)) => {
            let pcm = vis_inference_c::read_wav(path).map_err(|_| {
                format!(
                    "Cannot read {} as 16 kHz PCM16 or float32 WAV",
                    path.display()
                )
            })?;
            if pcm.is_empty() {
                return Err("The WAV contains no samples".into());
            }
            let row = Transcriber::open(dir)?.transcribe(&pcm, |_| {})?;
            println!("{}", output(&row)?);
            Ok(())
        }
        _ => Err(USAGE.into()),
    }
}

fn output(row: &Value) -> Result<Value, &'static str> {
    let mut segments = Vec::new();
    for segment in row["segments"].as_array().ok_or("Invalid transcript")? {
        let ms = |key: &str| {
            segment[key]
                .as_f64()
                .map(|s| (s * 1000.0).round() as u64)
                .ok_or("Invalid segment time")
        };
        segments.push(json!({
            "start_ms": ms("start")?,
            "end_ms": ms("end")?,
            "text": segment["text"].as_str().ok_or("Invalid segment text")?,
        }));
    }
    Ok(json!({"segments": segments}))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_segments_with_rounded_milliseconds_reach_stdout() {
        let row = json!({
            "text": "Dzień dobry!",
            "segments": [{"start": 0.1196, "end": 2.4001, "text": "Dzień dobry!"}]
        });
        assert_eq!(
            output(&row).unwrap(),
            json!({"segments": [{"start_ms": 120, "end_ms": 2400, "text": "Dzień dobry!"}]})
        );
        assert_eq!(
            output(&json!({"text": "", "segments": []})).unwrap(),
            json!({"segments": []})
        );
    }

    #[test]
    fn requires_an_explicit_directory_and_exactly_one_input_for_transcription() {
        for args in [
            "install",
            "install --models-dir models --input a.wav",
            "transcribe --input a.wav",
            "transcribe --models-dir models",
            "transcribe --models-dir models --input a.wav --input b.wav",
        ] {
            let args = args
                .split_whitespace()
                .map(OsString::from)
                .collect::<Vec<_>>();
            assert_eq!(run(&args).unwrap_err(), USAGE);
        }
    }
}
