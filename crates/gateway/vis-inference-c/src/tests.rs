use super::*;
use std::path::PathBuf;

#[cfg(unix)]
#[test]
#[ignore = "needs VIS_INFER_LLAMA_LIB_DIR and VIS_TEST_GGUF; run in isolation"]
fn text_generation_without_mtmd() {
    use d1::generate::{Generator, Prompt};
    use std::{fs, os::unix::fs::symlink, sync::atomic::AtomicBool};
    let lib = PathBuf::from(std::env::var_os("VIS_INFER_LLAMA_LIB_DIR").unwrap());
    let model = PathBuf::from(std::env::var_os("VIS_TEST_GGUF").unwrap());
    let dir = std::env::temp_dir().join(format!("text-only-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    assert!(matches!(d1::generate::probe(&dir), Err(d1::Error::Library)));
    for entry in fs::read_dir(&lib).unwrap() {
        let entry = entry.unwrap();
        let name = entry.file_name();
        if name.to_string_lossy().starts_with("libllama.")
            || name.to_string_lossy().starts_with("libggml")
        {
            symlink(entry.path(), dir.join(name)).unwrap();
        }
    }
    let caps = d1::generate::probe(&dir).unwrap();
    eprintln!("{caps:?}");
    assert!(
        !caps.media && caps.devices.iter().any(|d| d == "cpu"),
        "{caps:?}"
    );
    assert!(matches!(
        Generator::open(&dir, &model, Some(&model)),
        Err(d1::Error::Library)
    ));
    assert!(matches!(
        d1::Model::open(&dir, &model, &model, true),
        Err(d1::Error::Library)
    ));
    let mut generator = Generator::open(&dir, &model, None).unwrap();
    let prompt = Prompt {
        text: "The capital of France is",
        media: &[],
        audio: false,
        raw: true,
        max_tokens: 4,
        temperature: 0.0,
    };
    let state = AtomicBool::new(false);
    let reply = generator.generate(prompt, &state).unwrap();
    assert!(reply.generated_tokens > 0 && !reply.text.is_empty());
    assert!(matches!(
        generator.generate(
            Prompt {
                media: &[vec![1]],
                ..prompt
            },
            &state
        ),
        Err(d1::Error::Invalid)
    ));
    // Adding mtmd later must not invalidate an open text model.
    let mtmd = format!("libmtmd{}", std::env::consts::DLL_SUFFIX);
    if lib.join(&mtmd).exists() {
        symlink(lib.join(&mtmd), dir.join(mtmd)).unwrap();
        assert!(d1::generate::probe(&dir).unwrap().media);
        assert_eq!(generator.generate(prompt, &state).unwrap().text, reply.text);
    }
    fs::remove_dir_all(&dir).unwrap();
}

#[test]
fn offline_decision_loaders_can_share_libllama() {
    let Some(lib) = std::env::var_os("VIS_INFER_LLAMA_LIB_DIR").map(PathBuf::from) else {
        return;
    };
    let model = std::env::temp_dir().join(format!("missing-decision-{}.gguf", std::process::id()));
    assert!(!model.exists());
    // A missing library must not poison a later retry in the same process.
    assert!(matches!(
        d3::Model::open(&model, &model),
        Err(d3::Error::Library)
    ));
    // Both loaders must reach the model open, not fail at library or symbol resolution.
    let edge = d3::Model::open(&lib, &model);
    assert!(matches!(edge, Err(d3::Error::Model)), "{edge:?}");
    let liquid = d1::Model::open(&lib, &model, &model, true);
    assert!(matches!(liquid, Err(d1::Error::Model)), "{liquid:?}");
}

#[test]
fn a_missing_file_is_a_load_error() {
    let err = Model::open(Path::new("/nonexistent/model.tstt")).unwrap_err();
    assert!(matches!(err, Error::Load(_)), "{err:?}");
}

#[test]
fn a_garbage_file_is_a_load_error() {
    let path = std::env::temp_dir().join(format!(
        "vis-inference-c-garbage-{}.tstt",
        std::process::id()
    ));
    std::fs::write(&path, b"not a model at all, just bytes").unwrap();
    let err = Model::open(&path).unwrap_err();
    std::fs::remove_file(&path).ok();
    assert!(matches!(err, Error::Load(_)), "{err:?}");
}

#[test]
fn audio_checks_refuse_nan_and_too_long() {
    assert_eq!(
        check(&[0.0, f32::NAN]),
        Err(Error::Audio("non-finite sample"))
    );
    assert_eq!(
        check(&vec![0.0; MAX_SAMPLES + 1]),
        Err(Error::Audio("longer than one hour"))
    );
    assert_eq!(check(&[0.0; 3]), Ok(3));
}

/// Real model check: `VIS_INFER_MODEL=<giga.q8.tstt> VIS_INFER_WAV=<16 kHz wav> cargo test -p vis-inference-c real`.
fn real() -> Option<(Model, Vec<f32>)> {
    let model = PathBuf::from(std::env::var_os("VIS_INFER_MODEL")?);
    let pcm = read_wav(Path::new(&std::env::var_os("VIS_INFER_WAV")?)).unwrap();
    Some((Model::open(&model).unwrap(), pcm))
}

fn check_emissions(text: &str, tokens: &[TokenEmission], samples: usize) {
    let mut end = 0;
    let mut time = 0;
    for token in tokens {
        assert_eq!(token.bytes.start, end);
        assert!(text.get(token.bytes.clone()).is_some());
        assert!((0.0..=1.0).contains(&token.confidence), "{token:?}");
        assert!(token.time_ms >= time);
        assert_eq!(token.time_ms % 40, 0);
        assert!(token.time_ms * 16 < samples as u64);
        end = token.bytes.end;
        time = token.time_ms;
    }
    assert_eq!(end, text.len());
    if !tokens.is_empty() {
        assert!(
            tokens
                .iter()
                .any(|t| t.confidence > 0. && t.confidence < 1.)
        );
    }
}

#[test]
fn real_token_emissions_follow_each_reading_and_the_stream_clock() {
    let Some((model, pcm)) = real() else { return };
    model.set_threads(4).unwrap();
    let (main, latin) = model.transcribe_auto(&pcm).unwrap();
    assert_eq!(main.text, model.transcribe(&pcm, None).unwrap());
    assert!(!main.tokens.is_empty());
    check_emissions(&main.text, &main.tokens, pcm.len());
    check_emissions(&latin.text, &latin.tokens, pcm.len());
    for chunk_ms in [320, 640] {
        let mut stream = model.stream(chunk_ms, 4).unwrap();
        for piece in pcm.chunks(3217) {
            stream.feed(piece).unwrap();
        }
        stream.finish().unwrap();
        check_emissions(stream.text(), stream.tokens(), pcm.len());
        let mut whole = model.stream(chunk_ms, 4).unwrap();
        whole.feed(&pcm).unwrap();
        whole.finish().unwrap();
        assert_eq!(stream.text(), whole.text());
        assert_eq!(stream.tokens(), whole.tokens());
        assert!(stream.tokens().iter().any(|token| token.time_ms >= 640));
    }
    let (quiet, alternate) = model.transcribe_auto(&[0.; 16_000]).unwrap();
    assert_eq!(quiet, Reading::default());
    assert_eq!(alternate, Reading::default());
}

#[test]
fn real_full_and_stream_agree_on_words() {
    let Some((model, pcm)) = real() else { return };
    model.set_threads(4).unwrap();
    let full = model.transcribe(&pcm, Some(30.0)).unwrap();
    let mut stream = model.stream(640, 4).unwrap();
    for chunk in pcm.chunks(16_000 * 64 / 100) {
        stream.feed(chunk).unwrap();
    }
    stream.finish().unwrap();
    println!("full: {full}\nstream: {}", stream.text());
    assert!(full.contains("Tendulkar"), "{full:?}");
    let words = |s: &str| s.split_whitespace().count();
    assert!(
        words(stream.text()) * 2 >= words(&full),
        "{full:?} vs {:?}",
        stream.text()
    );
}

/// The int8 weights against the f32 ones:
/// `VIS_INFER_TTS_MODEL=<supertonic3.q8.tstt> VIS_INFER_TTS_MODEL_F32=<supertonic3.tstt> cargo test -p vis-inference-c tts_int8`.
/// Int8 must not change the pace of the flow matching (the duration predictor and the flow steps read the same text).
fn tts_model(name: &str) -> Option<Model> {
    let path = PathBuf::from(std::env::var_os(name)?);
    Some(Model::open(&path).unwrap())
}

fn peak(pcm: &[f32]) -> f32 {
    pcm.iter().fold(0.0, |m, s| m.max(s.abs()))
}

#[test]
fn tts_int8_and_f32_agree_on_length() {
    let (Some(q8), Some(f32)) = (
        tts_model("VIS_INFER_TTS_MODEL"),
        tts_model("VIS_INFER_TTS_MODEL_F32"),
    ) else {
        return;
    };
    for (language, text) in [
        ("pl", "Dzień dobry. To jest test polskiego głosu."),
        ("en", "Good morning. This is a test of the English voice."),
    ] {
        let a = q8.speak(text, language, "M1").unwrap();
        let b = f32.speak(text, language, "M1").unwrap();
        let ratio = a.len() as f64 / b.len() as f64;
        println!(
            "{language}: int8 {} f32 {} samples, peak {} / {}",
            a.len(),
            b.len(),
            peak(&a),
            peak(&b)
        );
        assert!(
            (ratio - 1.0).abs() < 0.02,
            "{language}: length ratio {ratio}"
        );
        assert!(peak(&a) > 0.05 && peak(&b) > 0.05, "{language}: silence");
        assert_eq!(q8.speak(text, language, "M1").unwrap(), a, "{language}");
    }
}

#[test]
fn a_missing_wav_is_a_load_error() {
    assert!(matches!(
        read_wav(Path::new("/nonexistent/a.wav")),
        Err(Error::Load(_))
    ));
}

#[test]
fn split_prefers_a_long_pause_to_a_shorter_deeper_dip() {
    for level in [0.2, 0.002] {
        let mut pcm = vec![level; 24 * 16_000];
        pcm[9 * 16_000..10 * 16_000].fill(level * 0.05);
        pcm[16 * 16_000..16 * 16_000 + 5120].fill(0.0);
        let cut = 9 * 16_000 + 8000;
        assert_eq!(split(&pcm, 20.0).unwrap(), [0..cut, cut..pcm.len()]);
    }
}

#[test]
fn split_keeps_the_late_dip_for_short_pauses() {
    let mut pcm = vec![0.2; 24 * 16_000];
    pcm[9 * 16_000..9 * 16_000 + 12_800].fill(0.0);
    pcm[16 * 16_000..16 * 16_000 + 5120].fill(0.0);
    let spans = split(&pcm, 20.0).unwrap();
    assert!((16 * 16_000..16 * 16_000 + 5120).contains(&spans[0].end));
}

#[test]
fn split_checks_the_tail_but_leaves_short_recordings_intact() {
    let mut pcm = vec![0.2; 27 * 16_000];
    pcm[7 * 16_000..8 * 16_000].fill(0.0);
    pcm[17 * 16_000..19 * 16_000].fill(0.0);
    let first = 7 * 16_000 + 8000;
    let second = 18 * 16_000;
    assert_eq!(
        split(&pcm, 20.0).unwrap(),
        [0..first, first..second, second..pcm.len()]
    );
    assert_eq!(split(&pcm[..second], 20.0).unwrap(), vec![0..second]);
}

#[test]
#[expect(
    clippy::as_conversions,
    reason = "test tone: the sample index becomes the phase"
)]
fn split_cuts_at_the_quiet_part_and_covers_all_audio() {
    // 50 s of tone with silence from 15.0 s to 15.5 s: a 20 s window cuts inside the silence.
    let mut pcm: Vec<f32> = (0..16_000 * 50_i32)
        .map(|i| (i as f32 * 0.05).sin() * 0.3)
        .collect();
    pcm[16_000 * 15..16_000 * 31 / 2].fill(0.0);
    let spans = split(&pcm, 20.0).unwrap();
    assert_eq!(spans.first().unwrap().start, 0);
    assert_eq!(spans.last().unwrap().end, pcm.len());
    assert!(spans.windows(2).all(|w| w[0].end == w[1].start));
    let cut = spans[0].end;
    assert!(
        (16_000 * 15..16_000 * 31 / 2).contains(&cut),
        "cut at {cut}"
    );
    assert!(spans.iter().all(|s| s.len() <= 16_000 * 20));
    assert_eq!(split(&pcm[..16_000], 20.0).unwrap(), vec![0..16_000]);
    assert_eq!(split(&pcm, 1.0), Err(Error::Option("chunk length")));
}

/// One parity fixture: a text, its Hugging Face token ids with [CLS]/[SEP], the f32 reference probabilities per
/// window and the byte range of the deciding window.
struct Fixture {
    name: String,
    prob: f32,
    span: (usize, usize),
    ids: Vec<u32>,
    text: String,
}

fn unescape(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }
        match chars.next() {
            Some('n') => out.push('\n'),
            Some('t') => out.push('\t'),
            Some('r') => out.push('\r'),
            Some(other) => out.push(other),
            None => out.push('\\'),
        }
    }
    out
}

fn fixtures() -> Vec<Fixture> {
    include_str!("../c/tests/bert_fixtures.tsv")
        .lines()
        .filter(|line| !line.is_empty())
        .map(|line| {
            let f: Vec<&str> = line.split('\t').collect();
            let nums = |s: &str| -> Vec<f32> {
                if s.is_empty() {
                    return Vec::new();
                }
                s.split(',').map(|x| x.parse().unwrap()).collect()
            };
            assert_eq!(nums(f[5]).len(), f[6].split(',').count(), "{}", f[0]);
            Fixture {
                name: f[0].to_owned(),
                prob: f[1].parse().unwrap(),
                span: (f[2].parse().unwrap(), f[3].parse().unwrap()),
                ids: f[4].split(',').map(|x| x.parse().unwrap()).collect(),
                text: unescape(f[7]),
            }
        })
        .collect()
}

/// Real model check: `VIS_INFER_BERT_MODEL=<model.vbrt> cargo test -p vis-inference-c bert`.
fn bert() -> Option<BertClassifier> {
    let path = PathBuf::from(std::env::var_os("VIS_INFER_BERT_MODEL")?);
    Some(BertClassifier::open(&path).unwrap())
}

#[test]
fn a_missing_bert_file_is_a_load_error() {
    let err = BertClassifier::open(Path::new("/nonexistent/model.vbrt")).unwrap_err();
    assert!(matches!(err, Error::Load(_)), "{err:?}");
}

#[test]
fn a_garbage_bert_file_is_a_load_error() {
    let err = BertClassifier::load(b"VBRT but then nothing that makes sense").unwrap_err();
    assert!(matches!(err, Error::Load(_)), "{err:?}");
}

#[test]
fn bert_tokenizer_matches_hugging_face_on_the_fixtures() {
    let Some(model) = bert() else { return };
    for f in fixtures() {
        // `tokenize` leaves out the [CLS]/[SEP] that a window adds around it.
        assert_eq!(
            model.tokenize(&f.text),
            f.ids[1..f.ids.len() - 1],
            "{}",
            f.name
        );
    }
}

#[test]
fn bert_probabilities_match_the_reference_model() {
    let Some(model) = bert() else { return };
    let mut worst = (0f32, String::new());
    let mut bad = Vec::new();
    for f in fixtures() {
        let got = model.score(&f.text).unwrap();
        let diff = (got.prob - f.prob).abs();
        println!(
            "{:22} ref {:.4} c {:.4} diff {:.4} window {:?}",
            f.name, f.prob, got.prob, diff, got.window
        );
        if (got.prob >= 0.5) != (f.prob >= 0.5) {
            bad.push(format!(
                "{}: flag differs (ref {:.4}, c {:.4})",
                f.name, f.prob, got.prob
            ));
        } else if diff >= 0.02 {
            bad.push(format!("{}: differs by {diff:.4}", f.name));
        }
        if got.window != (f.span.0..f.span.1) {
            bad.push(format!(
                "{}: window {:?}, ref {:?}",
                f.name, got.window, f.span
            ));
        }
        if diff > worst.0 {
            worst = (diff, f.name.clone());
        }
    }
    println!("worst fixture: {} {:.4}", worst.1, worst.0);
    assert!(bad.is_empty(), "{bad:#?}");
}

/// Speed check, one thread:
/// `VIS_INFER_BERT_MODEL=<model.vbrt> cargo test --release -p vis-inference-c -- --ignored --nocapture bert_speed`.
#[test]
#[ignore = "prints timings, asserts nothing"]
fn bert_speed() {
    let Some(model) = bert() else { return };
    let prose = "The build reads the lock file, resolves every pinned runtime and starts the sandbox for the session. \
                 A tool call is answered from the same process, so the model is loaded once per session. ";
    // The longest text that still fits one window: the window is 256 tokens, [CLS] and [SEP] included.
    let mut win = String::new();
    'grow: loop {
        for word in prose.split_whitespace() {
            let mut next = win.clone();
            next.push_str(word);
            next.push(' ');
            if model.tokenize(&next).len() > 254 {
                break 'grow;
            }
            win = next;
        }
    }
    let two_kb = prose.repeat(2_048 / prose.len() + 2);
    let one_mb = prose.repeat((1 << 20) / prose.len() + 2);
    let run = |label: &str, text: &str, reps: u32| -> f64 {
        let tokens = model.tokenize(text).len();
        let windows = if tokens + 2 <= 256 {
            1
        } else {
            1 + (tokens + 2 - 256).div_ceil(192)
        }
        .min(64); // the engine keeps at most this many windows of a long text
        let t = std::time::Instant::now();
        for _ in 0..reps {
            std::hint::black_box(model.score(text).unwrap());
        }
        let each = t.elapsed().as_secs_f64() * 1e3 / f64::from(reps);
        println!(
            "{label:11} {:>8} bytes {tokens:>7} tokens {windows:>3} windows {each:9.2} ms {:8.2} ms/window",
            text.len(),
            each / f64::from(u32::try_from(windows).unwrap())
        );
        each
    };
    println!("{}", model.info());
    run("warm", &one_mb, 1);
    run("empty", "", 20);
    run("window", &win, 20);
    run("prose-2kb", &two_kb, 10);
    run("tool-1mb", &one_mb, 1);
}

/// One SentencePiece parity fixture: a text, its Hugging Face ids with `<s>`/`</s>` and the f32 reference probability.
struct SpmFixture {
    model: String,
    name: String,
    prob: f32,
    span: (usize, usize),
    ids: Vec<u32>,
    text: String,
}

fn spm_fixtures() -> Vec<SpmFixture> {
    include_str!("../c/tests/spm_fixtures.tsv")
        .lines()
        .filter(|line| !line.is_empty())
        .map(|line| {
            let f: Vec<&str> = line.split('\t').collect();
            SpmFixture {
                model: f[0].to_owned(),
                name: f[1].to_owned(),
                prob: f[2].parse().unwrap(),
                span: (f[3].parse().unwrap(), f[4].parse().unwrap()),
                ids: f[5].split(',').map(|x| x.parse().unwrap()).collect(),
                text: unescape(f[6]),
            }
        })
        .collect()
}

/// The SentencePiece models are 100 MB each, so they come from the environment, one variable per model:
/// `VIS_INFER_BERT_MODEL_E5=<e5.vbrt> VIS_INFER_BERT_MODEL_MLM=<mlm.vbrt> cargo test -p vis-inference-c spm`.
fn spm_model(model: &str) -> Option<BertClassifier> {
    let var = format!("VIS_INFER_BERT_MODEL_{}", model.to_uppercase());
    let path = std::env::var_os(var)?;
    Some(BertClassifier::open(Path::new(&path)).unwrap())
}

#[test]
fn spm_tokenizer_matches_hugging_face_on_the_fixtures() {
    for model in ["e5", "mlm"] {
        let Some(clf) = spm_model(model) else {
            continue;
        };
        for f in spm_fixtures().iter().filter(|f| f.model == model) {
            // `tokenize` leaves out the <s>/</s> that a window adds around it.
            assert_eq!(
                clf.tokenize(&f.text),
                f.ids[1..f.ids.len() - 1],
                "{} {}",
                model,
                f.name
            );
        }
    }
}

#[test]
fn spm_probabilities_match_the_reference_model() {
    let mut bad = Vec::new();
    let mut seen = 0;
    for model in ["e5", "mlm"] {
        let Some(clf) = spm_model(model) else {
            continue;
        };
        for f in spm_fixtures().iter().filter(|f| f.model == model) {
            seen += 1;
            let got = clf.score(&f.text).unwrap();
            let diff = (got.prob - f.prob).abs();
            println!(
                "{model:4} {:14} ref {:.4} c {:.4} diff {diff:.4} window {:?}",
                f.name, f.prob, got.prob, got.window
            );
            if diff >= 0.02 {
                bad.push(format!(
                    "{model} {}: differs by {diff:.4} (ref {:.4}, c {:.4})",
                    f.name, f.prob, got.prob
                ));
            }
            // The deciding window is the reference one for a single-window text (with more windows, quantization noise
            // may pick a near-tie), and for a text whose tokens cover bytes at all.
            if f.ids.len() <= 256 && f.span != (0, 0) && got.window != (f.span.0..f.span.1) {
                bad.push(format!(
                    "{model} {}: window {:?}, reference {:?}",
                    f.name, got.window, f.span
                ));
            }
        }
    }
    assert!(bad.is_empty(), "{bad:#?}");
    println!("{seen} fixtures");
}

#[test]
fn spm_scores_do_not_depend_on_a_leading_shortcut() {
    // A secret marker is masked text like any other: the model scores it, the tokenizer keeps it a plain piece run.
    let Some(clf) = spm_model("e5") else { return };
    let masked = concat!("the config holds ", "[sec", "ret:TOKEN] and src/app.rs");
    let plain = "the config holds [redacted] and src/app.rs";
    let a = clf.score(masked).unwrap();
    let b = clf.score(plain).unwrap();
    println!("masked {:.4} plain {:.4}", a.prob, b.prob);
    assert!(a.prob.is_finite() && b.prob.is_finite());
}

/// The loaded image is the file, byte for byte: the weights are used in place, no f32 copy of them is kept.
#[test]
fn the_loaded_image_is_the_model_file() {
    let path = PathBuf::from(std::env::var_os("VIS_INFER_BERT_MODEL_E5").unwrap_or_default());
    if path.as_os_str().is_empty() {
        return;
    }
    let clf = BertClassifier::open(&path).unwrap();
    assert_eq!(
        clf.size(),
        usize::try_from(std::fs::metadata(&path).unwrap().len()).unwrap()
    );
    assert!(clf.info().starts_with("bert "), "{}", clf.info());
}

#[test]
fn speaks_polish_with_a_preset_voice() {
    let Ok(path) = std::env::var("VIS_INFER_TTS_MODEL") else {
        return;
    };
    let model = Model::open(std::path::Path::new(&path)).unwrap();
    let pcm = model
        .speak("Dzień dobry, to jest test.", "pl", "M1")
        .unwrap();
    let seconds = pcm.len() as f32 / TTS_RATE as f32;
    assert!((1.0..6.0).contains(&seconds), "{seconds} s");
    assert!(pcm.iter().all(|s| s.is_finite()));
    assert!(pcm.iter().any(|s| s.abs() > 0.05), "silent output");
    assert_eq!(
        model.speak("x", "pl", "Q9"),
        Err(Error::Option("text, language or voice"))
    );
}

/// A tiny `.vvad` image (one FSMN layer, H = P = 16, two taps) with fixed f32 weights.
fn tiny_vad() -> Vec<u8> {
    let (h, p, n) = (16usize, 16usize, 2usize);
    let wave = |len: usize, k: f32| -> Vec<f32> {
        (0..len)
            .map(|i| ((i as f32 * k).sin() * 0.3).clamp(-1.0, 1.0))
            .collect()
    };
    let tensors: Vec<(&str, Vec<usize>, Vec<f32>)> = vec![
        ("fe.window", vec![400], vec![1.0; 400]),
        (
            "fe.fb",
            vec![80 * 256],
            (0..80 * 256)
                .map(|i| if i % 256 == i / 256 + 2 { 1.0 } else { 0.0 })
                .collect(),
        ),
        ("fe.mean", vec![80], vec![10.0; 80]),
        ("fe.istd", vec![80], vec![0.2; 80]),
        ("in.fc1.w", vec![h, 80], wave(h * 80, 0.37)),
        ("in.fc1.b", vec![h], wave(h, 0.11)),
        ("in.fc2.w", vec![p, h], wave(p * h, 0.53)),
        ("in.fc2.b", vec![p], wave(p, 0.29)),
        ("in.mem", vec![n * p], wave(n * p, 0.71)),
        ("dnn.w", vec![h, p], wave(h * p, 0.19)),
        ("dnn.b", vec![h], wave(h, 0.43)),
        ("out.w", vec![h], wave(h, 0.61)),
        ("out.b", vec![1], vec![0.1]),
    ];
    let words = [
        1u32,
        tensors.len() as u32,
        1,
        h as u32,
        p as u32,
        n as u32,
        80,
    ];
    fixture(b"VVAD", &words, &tensors, None)
}

/// The speech and text models have the same tensor directory.
fn fixture(
    magic: &[u8],
    words: &[u32],
    tensors: &[(&str, Vec<usize>, Vec<f32>)],
    tokenizer: Option<&[u8]>,
) -> Vec<u8> {
    let mut head = magic.to_vec();
    for i in 0..18 {
        head.extend_from_slice(&words.get(i).copied().unwrap_or(0).to_le_bytes());
    }
    let base = (head.len() + 128 * (tensors.len() + usize::from(tokenizer.is_some())))
        .next_multiple_of(64);
    let mut data = Vec::new();
    for (name, shape, values) in tensors {
        data.resize(data.len().next_multiple_of(64), 0);
        let mut entry = [0u8; 128];
        entry[..name.len()].copy_from_slice(name.as_bytes());
        let mut dims = [1u32; 4];
        for (d, s) in dims.iter_mut().zip(shape) {
            *d = *s as u32;
        }
        let mut at = 64;
        for word in [
            0,
            shape.len() as u32,
            dims[0],
            dims[1],
            dims[2],
            dims[3],
            0,
            0,
        ] {
            entry[at..at + 4].copy_from_slice(&word.to_le_bytes());
            at += 4;
        }
        entry[96..104].copy_from_slice(&((base + data.len()) as u64).to_le_bytes());
        entry[104..112].copy_from_slice(&((values.len() * 4) as u64).to_le_bytes());
        head.extend_from_slice(&entry);
        data.extend(values.iter().flat_map(|v| v.to_le_bytes()));
    }
    if let Some(bytes) = tokenizer {
        data.resize(data.len().next_multiple_of(64), 0);
        let mut entry = [0u8; 128];
        entry[..8].copy_from_slice(b"bpe.data");
        entry[64] = 3;
        entry[68] = 1;
        entry[72..76].copy_from_slice(&(bytes.len() as u32).to_le_bytes());
        entry[96..104].copy_from_slice(&((base + data.len()) as u64).to_le_bytes());
        entry[104..112].copy_from_slice(&(bytes.len() as u64).to_le_bytes());
        head.extend_from_slice(&entry);
        data.extend_from_slice(bytes);
    }
    head.resize(base, 0);
    head.extend_from_slice(&data);
    head
}

#[test]
fn vad_frames_do_not_depend_on_how_audio_is_split() {
    let vad = Vad::load(&tiny_vad()).unwrap();
    let audio: Vec<f32> = (0..16_000)
        .map(|i| (i as f32 * 0.05).sin() * 0.4 * (i as f32 / 16_000.0))
        .collect();
    let whole = vad.stream().unwrap().feed(&audio).unwrap();
    assert_eq!(whole.len(), (audio.len() - VAD_WINDOW) / VAD_HOP + 1);
    assert!(whole.iter().all(|p| (0.0..=1.0).contains(p)), "{whole:?}");
    let mut stream = vad.stream().unwrap();
    let mut parts = Vec::new();
    for piece in audio.chunks(320) {
        parts.extend(stream.feed(piece).unwrap());
    }
    assert_eq!(parts, whole);
    stream.reset();
    assert_eq!(stream.feed(&audio[..399]).unwrap(), Vec::<f32>::new());
    assert_eq!(stream.feed(&audio[399..400]).unwrap(), whole[..1].to_vec());
}

#[test]
fn vad_refuses_bad_audio_and_bad_files() {
    let vad = Vad::load(&tiny_vad()).unwrap();
    let mut stream = vad.stream().unwrap();
    assert_eq!(
        stream.feed(&[0.0, f32::NAN]),
        Err(Error::Audio("non-finite sample"))
    );
    assert_eq!(
        stream.feed(&[0.0; 400]).unwrap().len(),
        1,
        "a refused feed takes nothing"
    );
    assert!(matches!(
        Vad::load(b"VVAD but nothing else"),
        Err(Error::Load(_))
    ));
    assert!(matches!(
        Vad::open(Path::new("/nonexistent/vad.vvad")),
        Err(Error::Load(_))
    ));
    let mut cut = tiny_vad();
    cut.truncate(cut.len() - 4);
    assert!(matches!(Vad::load(&cut), Err(Error::Load(_))));
}

/// Real model check: `VIS_INFER_VAD=<fireredvad.vvad> VIS_INFER_WAV=<16 kHz speech wav> cargo test -p vis-inference-c real_vad`.
#[test]
fn real_vad_hears_speech_and_not_silence() {
    let (Some(model), Some(wav)) = (
        std::env::var_os("VIS_INFER_VAD"),
        std::env::var_os("VIS_INFER_WAV"),
    ) else {
        return;
    };
    let vad = Vad::open(Path::new(&model)).unwrap();
    let pcm = read_wav(Path::new(&wav)).unwrap();
    let speech = vad.stream().unwrap().feed(&pcm).unwrap();
    assert!(
        speech.iter().filter(|p| **p >= 0.5).count() * 5 > speech.len(),
        "speech under 20%"
    );
    let quiet = vad.stream().unwrap().feed(&vec![0.0; 32_000]).unwrap();
    assert!(quiet.iter().all(|p| *p < 0.5), "{quiet:?}");
}

/// Two attention heads, one global layer and one local layer with radius 1.
/// The same deterministic weights and inputs run through ModernBertForSequenceClassification.
fn tiny_modern() -> Vec<u8> {
    let mut bpe = b"BPE1".to_vec();
    let fields = [
        8u32, 0, 6, 100, 23, 124, 2, 140, 3, 144, 1, 160, 0, 160, 0, 160, 0, 160, 0, 160, 0, 0, 3,
        0,
    ];
    bpe.extend(fields.into_iter().flat_map(u32::to_le_bytes));
    bpe.extend_from_slice("?\0<\0>\0▁\0a\0b\0ab\0▁ab\0\0".as_bytes());
    bpe.extend([4u32, 5, 3, 6].into_iter().flat_map(u32::to_le_bytes));
    bpe.extend_from_slice("▁\0".as_bytes());
    bpe.extend([4u32, 0, 0, 0].into_iter().flat_map(u32::to_le_bytes));
    let matrix = |name, rows, offset| {
        let values = (offset..offset + rows * 16)
            .map(|i| (((i * 13 + 3) % 37) as f32 - 18.) / 128.)
            .collect();
        (name, vec![rows, 16], values)
    };
    let norm = |name| (name, vec![16], vec![1.; 16]);
    let tensors = vec![
        ("cfg.eps", vec![1], vec![1e-5]),
        ("cfg.modern", vec![4], vec![10000., 10000., 2., 1.]),
        matrix("e.word", 8, 0),
        norm("e.ln.g"),
        matrix("l0.att.q.w", 16, 0),
        matrix("l0.att.k.w", 16, 256),
        matrix("l0.att.v.w", 16, 512),
        matrix("l0.att.o.w", 16, 0),
        norm("l0.out.ln.g"),
        matrix("l0.ffn.1.w", 32, 0),
        matrix("l0.ffn.2.w", 16, 0),
        norm("l1.att.ln.g"),
        matrix("l1.att.q.w", 16, 0),
        matrix("l1.att.k.w", 16, 256),
        matrix("l1.att.v.w", 16, 512),
        matrix("l1.att.o.w", 16, 0),
        norm("l1.out.ln.g"),
        matrix("l1.ffn.1.w", 32, 0),
        matrix("l1.ffn.2.w", 16, 0),
        norm("final.ln.g"),
        matrix("head.pool.w", 16, 0),
        norm("head.ln.g"),
        matrix("head.w", 1, 16),
        ("head.b", vec![1], vec![0.1]),
    ];
    let words = [
        1,
        tensors.len() as u32 + 1,
        2,
        16,
        2,
        16,
        8,
        32,
        1,
        2,
        16,
        10,
        4,
        0,
        1,
        2,
        0,
        64,
    ];
    fixture(b"VBRT", &words, &tensors, Some(&bpe))
}

#[test]
fn modern_bert_matches_the_reference_without_external_weights() {
    let mut image = tiny_modern();
    let model = BertClassifier::load(&image).unwrap();
    assert_eq!(model.tokenize("ab a ab"), [7, 3, 4, 7]);
    for (input, expected) in [
        ("ab", 0.421_299_7),
        ("ab a ab", 0.417_722_85),
        ("ab ab ab ab ab", 0.423_409_5),
    ] {
        let p = model.score(input).unwrap().prob;
        assert!(
            (p - expected).abs() < 0.000_02,
            "{input}: {p} vs {expected}"
        );
    }
    image.pop();
    assert!(BertClassifier::load(&image).is_err());
}

#[cfg(target_os = "macos")]
#[test]
fn rejected_llama_stays_loaded_across_probes() {
    use std::{fs, process::Command};

    let dir = std::env::temp_dir().join(format!("rejected-llama-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    // Like GGML, the fixture runs a constructor before the ABI check.
    fs::write(
        dir.join("stub.c"),
        r#"#include <stdio.h>
        __attribute__((constructor)) static void loaded(void) {
            FILE *log = fopen(LOG_PATH, "a");
            if (log) { fputc('x', log); fclose(log); }
        }"#,
    )
    .unwrap();
    let log = dir.join("loads");
    assert!(
        Command::new("cc")
            .current_dir(&dir)
            .arg(format!("-DLOG_PATH=\"{}\"", log.display()))
            .args(["-dynamiclib", "stub.c", "-o", "libllama.dylib"])
            .status()
            .unwrap()
            .success()
    );
    for _ in 0..2 {
        assert!(matches!(d1::generate::probe(&dir), Err(d1::Error::Library)));
        assert!(matches!(
            d3::Model::open(&dir, &log),
            Err(d3::Error::Library)
        ));
    }
    let loads = fs::read(log).unwrap();
    fs::remove_dir_all(dir).unwrap();
    assert_eq!(loads, b"x");
}
