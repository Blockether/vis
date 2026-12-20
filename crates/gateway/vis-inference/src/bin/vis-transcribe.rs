use serde_json::{Value, json};
use std::{env, ffi::OsString, path::Path, process::ExitCode};
use vis_gateway_core::ports::ASR_LANGUAGES;
use vis_inference::{AsrResult, ConfidenceMethod, Transcriber, TranscriptMode};

const USAGE: &str = "Usage:
  vis-transcribe status --models-dir DIR
  vis-transcribe install --models-dir DIR
  vis-transcribe transcribe --models-dir DIR [--language CODE] [--mode verbatim|clean] [--confidence-method geometric|arithmetic] --input A.wav [--input B.wav ...]";

fn main() -> ExitCode {
    let args = env::args_os().skip(1).collect::<Vec<_>>();
    match run(&args, |event| println!("{event}")) {
        Ok(result) => {
            println!("{result}");
            ExitCode::SUCCESS
        }
        Err(error) => {
            println!("{error}");
            ExitCode::FAILURE
        }
    }
}

fn error(code: &str, message: &str) -> Value {
    json!({"event": "error", "code": code, "error": message})
}

fn run(args: &[OsString], mut emit: impl FnMut(Value)) -> Result<Value, Value> {
    let usage = || error("invalid_arguments", USAGE);
    let (command, options) = args.split_first().ok_or_else(usage)?;
    let mut models_dir = None;
    let mut language = None;
    let mut mode = None;
    let mut confidence_method = None;
    let mut inputs = Vec::new();
    for pair in options.chunks(2) {
        let [flag, value] = pair else {
            return Err(usage());
        };
        if value.is_empty() || value.as_encoded_bytes().starts_with(b"--") {
            return Err(usage());
        }
        match flag.to_str() {
            Some("--models-dir") if models_dir.is_none() => models_dir = Some(Path::new(value)),
            Some("--input") => inputs.push(Path::new(value)),
            Some("--confidence-method")
                if command == "transcribe" && confidence_method.is_none() =>
            {
                confidence_method = Some(match value.to_str() {
                    Some("geometric") => ConfidenceMethod::Geometric,
                    Some("arithmetic") => ConfidenceMethod::Arithmetic,
                    _ => {
                        return Err(error(
                            "unsupported_confidence_method",
                            "Use geometric or arithmetic",
                        ));
                    }
                });
            }
            Some("--mode") if command == "transcribe" && mode.is_none() => {
                mode = Some(match value.to_str() {
                    Some("verbatim") => TranscriptMode::Verbatim,
                    Some("clean") => TranscriptMode::Clean,
                    _ => return Err(error("unsupported_mode", "Use verbatim or clean")),
                });
            }
            Some("--language") if command == "transcribe" && language.is_none() => {
                let code = value.to_str().ok_or_else(usage)?;
                if code != "auto" && !ASR_LANGUAGES.contains(&code) {
                    return Err(error(
                        "unsupported_language",
                        &format!(
                            "Use auto or one of these language codes: {}",
                            ASR_LANGUAGES.join(", ")
                        ),
                    ));
                }
                language = Some(code);
            }
            _ => return Err(usage()),
        }
    }
    let dir = models_dir.ok_or_else(usage)?;
    match command.to_str() {
        Some("status") if inputs.is_empty() => Ok(status(dir)),
        Some("install") if inputs.is_empty() => {
            Transcriber::install(dir, |model, stage, percent| {
                emit(json!({
                    "event": "install-progress", "model": model,
                    "stage": stage, "progress": percent as f64 / 100.0,
                }));
            })
            .map_err(|_| error("install_failed", "Could not install the speech models"))?;
            Ok(status(dir))
        }
        Some("transcribe") if !inputs.is_empty() => transcribe(
            dir,
            &inputs,
            language.filter(|code| *code != "auto"),
            mode.unwrap_or_default(),
            confidence_method.unwrap_or_default(),
            emit,
        ),
        _ => Err(usage()),
    }
}

fn status(dir: &Path) -> Value {
    let models = Transcriber::status(dir);
    json!({
        "event": "status",
        "asr_model_installed": models.asr,
        "vad_model_installed": models.vad,
    })
}

fn transcribe(
    dir: &Path,
    inputs: &[&Path],
    language: Option<&str>,
    mode: TranscriptMode,
    confidence_method: ConfidenceMethod,
    mut emit: impl FnMut(Value),
) -> Result<Value, Value> {
    let transcriber = Transcriber::open(dir)
        .map_err(|_| {
            let models = Transcriber::status(dir);
            if models.asr && models.vad {
                error("model_load_failed", "Could not load the speech models")
            } else {
                error(
                    "models_missing",
                    "Install both speech models before transcribing",
                )
            }
        })?
        .with_confidence_method(confidence_method);
    let mut result = Transcript::default();
    for (index, path) in inputs.iter().enumerate() {
        let failure = |code: &str, message: &str| {
            let mut value = error(code, message);
            value["input_index"] = json!(index);
            value
        };
        let mut progress = |percent: u32| {
            emit(json!({
                "event": "progress", "input_index": index,
                "progress": (index as f64 + f64::from(percent) / 100.0) / inputs.len() as f64,
            }));
        };
        progress(0);
        let wav = vis_inference_c::Wav::open(path)
            .map_err(|_| failure("invalid_wav", "Expected a 16 kHz PCM16 or float32 WAV"))?;
        if wav.sample_count() == 0 {
            return Err(failure("invalid_wav", "The WAV contains no samples"));
        }
        let row = transcriber
            .transcribe_wav(wav, language, mode, &mut progress)
            .map_err(|_| failure("transcription_failed", "Could not transcribe the recording"))?;
        result.append(index, row);
        progress(100);
    }
    Ok(result.into_json())
}

/// Each input keeps its own clock. Only the caller knows the recording start offsets.
#[derive(Default)]
struct Transcript {
    segments: Vec<Value>,
    words: Vec<Value>,
}

impl Transcript {
    fn append(&mut self, index: usize, result: AsrResult) {
        let timed = |text: String, start: f64, end: f64| {
            json!({
                "input_index": index,
                "start_ms": (start * 1000.0).round() as u64,
                "end_ms": (end * 1000.0).round() as u64,
                "text": text,
            })
        };
        for segment in result.segments() {
            self.segments.push(timed(
                segment.text,
                segment.start_seconds,
                segment.end_seconds,
            ));
        }
        for word in result.words {
            let mut item = timed(word.text, word.start_seconds, word.end_seconds);
            if let Some(confidence) = word.confidence {
                item["confidence"] = json!(confidence);
            }
            self.words.push(item);
        }
    }

    fn into_json(self) -> Value {
        let mut result = json!({"event": "result"});
        result["segments"] = Value::Array(self.segments);
        result["words"] = Value::Array(self.words);
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn overlapping_words_keep_their_input_clock_even_after_a_silent_track() {
        let word = |text: &str, start_seconds, end_seconds, confidence| vis_inference::TimedWord {
            text: text.into(),
            start_seconds,
            end_seconds,
            confidence,
        };
        let mut result = Transcript::default();
        result.append(
            0,
            AsrResult::from_words(
                vec![
                    word("Dzień", 0.1196, 0.5, None),
                    word("dobry!", 0.6, 1.1001, None),
                ],
                None,
            ),
        );
        result.append(1, AsrResult::default());
        result.append(
            2,
            AsrResult::from_words(vec![word("Tak.", 0.32, 0.68, Some(0.75))], None),
        );
        assert_eq!(
            result.into_json(),
            json!({
                "event": "result",
                "segments": [
                    {"input_index": 0, "start_ms": 120, "end_ms": 1100, "text": "Dzień dobry!"},
                    {"input_index": 2, "start_ms": 320, "end_ms": 680, "text": "Tak."}
                ],
                "words": [
                    {"input_index": 0, "start_ms": 120, "end_ms": 500, "text": "Dzień"},
                    {"input_index": 0, "start_ms": 600, "end_ms": 1100, "text": "dobry!"},
                    {"input_index": 2, "start_ms": 320, "end_ms": 680, "text": "Tak.", "confidence": 0.75}
                ]
            })
        );
    }

    #[test]
    fn requires_a_model_directory_and_inputs_only_for_transcription() {
        for args in [
            "install",
            "install --models-dir models --input a.wav",
            "install --models-dir models --language pl",
            "status --models-dir models --language auto",
            "status --models-dir models --mode clean",
            "install --models-dir models --mode verbatim",
            "install --models-dir models --confidence-method geometric",
            "status --models-dir models --confidence-method arithmetic",
            "transcribe --models-dir models --input a.wav --confidence-method",
            "transcribe --models-dir models --input a.wav --confidence-method arithmetic --confidence-method geometric",
            "transcribe --models-dir models --input a.wav --mode",
            "transcribe --models-dir models --input a.wav --mode verbatim --mode clean",
            "status --models-dir models --input a.wav",
            "status --models-dir models --models-dir other",
            "transcribe --input a.wav",
            "transcribe --models-dir models",
            "transcribe --models-dir models --input a.wav --language",
            "transcribe --models-dir models --input a.wav --language auto --language pl",
        ] {
            let args = args
                .split_whitespace()
                .map(OsString::from)
                .collect::<Vec<_>>();
            assert_eq!(run(&args, |_| {}).unwrap_err()["code"], "invalid_arguments");
        }
    }

    #[test]
    fn unsupported_confidence_method_fails_before_opening_models_or_audio() {
        let args = "transcribe --models-dir missing --input recording.wav --confidence-method min"
            .split_whitespace()
            .map(OsString::from)
            .collect::<Vec<_>>();
        let failure = run(&args, |_| panic!("unexpected progress")).unwrap_err();
        assert_eq!(failure["code"], "unsupported_confidence_method");
    }

    #[test]
    fn unsupported_mode_fails_before_opening_models_or_audio() {
        let args = "transcribe --models-dir missing --input recording.wav --mode raw"
            .split_whitespace()
            .map(OsString::from)
            .collect::<Vec<_>>();
        let failure = run(&args, |_| panic!("unexpected progress")).unwrap_err();
        assert_eq!(failure["code"], "unsupported_mode");
    }

    #[test]
    fn unsupported_language_fails_before_opening_models_or_audio() {
        let args = "transcribe --models-dir missing --input recording.wav --language xx"
            .split_whitespace()
            .map(OsString::from)
            .collect::<Vec<_>>();
        let failure = run(&args, |_| panic!("unexpected progress")).unwrap_err();
        assert_eq!(failure["code"], "unsupported_language");
        assert!(failure["error"].as_str().unwrap().contains("pl"));
    }
}
