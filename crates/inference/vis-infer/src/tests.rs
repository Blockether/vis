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
