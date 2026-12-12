use super::*;
use std::path::PathBuf;

#[test]
fn a_missing_file_is_a_load_error() {
    let err = Model::open(Path::new("/nonexistent/model.tstt")).unwrap_err();
    assert!(matches!(err, Error::Load(_)), "{err:?}");
}

#[test]
fn a_garbage_file_is_a_load_error() {
    let path = std::env::temp_dir().join(format!("vis-infer-garbage-{}.tstt", std::process::id()));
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

/// Real model check: `VIS_INFER_MODEL=<giga.q8.tstt> VIS_INFER_WAV=<16 kHz wav> cargo test -p vis-infer real`.
fn real() -> Option<(Model, Vec<f32>)> {
    let model = PathBuf::from(std::env::var_os("VIS_INFER_MODEL")?);
    let pcm = read_wav(Path::new(&std::env::var_os("VIS_INFER_WAV")?)).unwrap();
    Some((Model::open(&model).unwrap(), pcm))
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

#[test]
fn a_missing_wav_is_a_load_error() {
    assert!(matches!(
        read_wav(Path::new("/nonexistent/a.wav")),
        Err(Error::Load(_))
    ));
}

#[test]
fn split_cuts_at_the_quiet_part_and_covers_all_audio() {
    // 50 s of tone with silence from 15.0 s to 15.5 s: a 20 s window cuts inside the silence.
    let mut pcm: Vec<f32> = (0..16_000 * 50)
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
                ids: nums(f[4]).iter().map(|x| *x as u32).collect(),
                text: unescape(f[7]),
            }
        })
        .collect()
}

/// Real model check: `VIS_INFER_BERT_MODEL=<model.vbrt> cargo test -p vis-infer bert`.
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
/// `VIS_INFER_BERT_MODEL=<model.vbrt> cargo test --release -p vis-infer -- --ignored --nocapture bert_speed`.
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
            each / windows as f64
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
