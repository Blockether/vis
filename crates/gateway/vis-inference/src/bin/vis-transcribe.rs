#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use std::{env, ffi::OsString, path::Path, process::ExitCode};
use vis_inference::transcription::{
    self, ErrorCode, Event, Failure, Transcript, error, line, status,
};
use vis_inference::{ConfidenceMethod, Transcriber, TranscriptMode};

const USAGE: &str = "Usage:
  vis-transcribe status --models-dir DIR
  vis-transcribe install --models-dir DIR
  vis-transcribe transcribe --models-dir DIR [--language CODE] [--mode verbatim|clean] [--confidence-method geometric|arithmetic] --input A.wav [--input B.wav ...]";

#[expect(
    clippy::print_stdout,
    reason = "the JSON lines on stdout are the output of this tool"
)]
fn main() -> ExitCode {
    let args = env::args_os().skip(1).collect::<Vec<_>>();
    let reply = run(&args, |event| println!("{}", line(Ok(event))));
    let code = if reply.is_ok() {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    };
    println!("{}", line(reply));
    code
}

fn real(count: impl TryInto<u32>) -> f64 {
    f64::from(count.try_into().unwrap_or(u32::MAX))
}

fn run(args: &[OsString], mut emit: impl FnMut(Event)) -> Result<Event, Failure> {
    let usage = || error(ErrorCode::InvalidArguments, USAGE);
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
                            ErrorCode::UnsupportedConfidenceMethod,
                            "Use geometric or arithmetic",
                        ));
                    }
                });
            }
            Some("--mode") if command == "transcribe" && mode.is_none() => {
                mode = Some(transcription::mode(value.to_str().unwrap_or_default())?);
            }
            Some("--language") if command == "transcribe" && language.is_none() => {
                language = Some(transcription::language(value.to_str().ok_or_else(usage)?)?);
            }
            _ => return Err(usage()),
        }
    }
    let dir = models_dir.ok_or_else(usage)?;
    match command.to_str() {
        Some("status") if inputs.is_empty() => Ok(status(dir)),
        Some("install") if inputs.is_empty() => {
            Transcriber::install(dir, |model, stage, percent| {
                emit(Event::InstallProgress {
                    model: model.into(),
                    stage: stage.into(),
                    progress: percent as f64 / 100.0,
                });
            })
            .map_err(|_| {
                error(
                    ErrorCode::InstallFailed,
                    "Could not install the speech models",
                )
            })?;
            Ok(status(dir))
        }
        Some("transcribe") if !inputs.is_empty() => transcribe(
            dir,
            &inputs,
            language.flatten(),
            mode.unwrap_or(TranscriptMode::Verbatim),
            confidence_method.unwrap_or_default(),
            emit,
        ),
        _ => Err(usage()),
    }
}

fn transcribe(
    dir: &Path,
    inputs: &[&Path],
    language: Option<&str>,
    mode: TranscriptMode,
    confidence_method: ConfidenceMethod,
    mut emit: impl FnMut(Event),
) -> Result<Event, Failure> {
    let transcriber = Transcriber::open(dir)
        .map_err(|_| {
            let models = Transcriber::status(dir);
            if models.asr && models.vad {
                error(
                    ErrorCode::ModelLoadFailed,
                    "Could not load the speech models",
                )
            } else {
                error(
                    ErrorCode::ModelsMissing,
                    "Install both speech models before transcribing",
                )
            }
        })?
        .with_confidence_method(confidence_method);
    let mut result = Transcript::default();
    for (index, path) in (0_u64..).zip(inputs) {
        let failure = |code, message: &str| Failure {
            input_index: Some(index),
            ..error(code, message)
        };
        let mut progress = |percent: u32| {
            emit(Event::Progress {
                input_index: index,
                progress: (real(index) + f64::from(percent) / 100.0) / real(inputs.len()),
            });
        };
        progress(0);
        let wav = vis_inference_c::Wav::open(path).map_err(|_| {
            failure(
                ErrorCode::InvalidWav,
                "Expected a 16 kHz PCM16 or float32 WAV",
            )
        })?;
        if wav.sample_count() == 0 {
            return Err(failure(
                ErrorCode::InvalidWav,
                "The WAV contains no samples",
            ));
        }
        let row = transcriber
            .transcribe_wav(wav, language, mode, &mut progress)
            .map_err(|_| {
                failure(
                    ErrorCode::TranscriptionFailed,
                    "Could not transcribe the recording",
                )
            })?;
        result.append(index, row);
        progress(100);
    }
    Ok(result.into_event(None))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_inference::AsrResult;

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
            AsrResult::from_words(vec![word("Tak.", 0.32, 0.68, Some(0.72))], None),
        );
        assert_eq!(
            json!(result.into_event(None)),
            json!({
                "event": "result",
                "segments": [
                    {"input_index": 0, "start_ms": 120, "end_ms": 1100, "text": "Dzień dobry!"},
                    {"input_index": 2, "start_ms": 320, "end_ms": 680, "text": "Tak."}
                ],
                "words": [
                    {"input_index": 0, "start_ms": 120, "end_ms": 500, "text": "Dzień"},
                    {"input_index": 0, "start_ms": 600, "end_ms": 1100, "text": "dobry!"},
                    {"input_index": 2, "start_ms": 320, "end_ms": 680, "text": "Tak.", "confidence": 0.72}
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
            assert_eq!(
                run(&args, |_| {}).unwrap_err().code,
                ErrorCode::InvalidArguments
            );
        }
    }

    #[test]
    fn unsupported_choices_fail_before_opening_models_or_audio() {
        for (flag, code) in [
            (
                "--confidence-method min",
                ErrorCode::UnsupportedConfidenceMethod,
            ),
            ("--mode raw", ErrorCode::UnsupportedMode),
            ("--language xx", ErrorCode::UnsupportedLanguage),
        ] {
            let args = format!("transcribe --models-dir missing --input recording.wav {flag}")
                .split_whitespace()
                .map(OsString::from)
                .collect::<Vec<_>>();
            let failure = run(&args, |_| panic!("unexpected progress")).unwrap_err();
            assert_eq!(failure.code, code);
        }
    }
}
