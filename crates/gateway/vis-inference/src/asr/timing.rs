//! GigaAM tokens cover UTF-8 byte ranges and one 40 ms encoder frame.
use super::{RATE, Score, seconds};
use crate::{AsrResult, ConfidenceMethod, TimedWord};
use vis_inference_c::{Error, TokenEmission};

pub(super) fn from_tokens(
    text: &str,
    tokens: &[TokenEmission],
    samples: usize,
    method: ConfidenceMethod,
) -> Result<AsrResult, Error> {
    let mut chars = Vec::with_capacity(text.len());
    let mut offset = 0;
    for (index, token) in tokens.iter().enumerate() {
        if token.bytes.start != offset {
            return Err(Error::Decode);
        }
        let piece = text.get(token.bytes.clone()).ok_or(Error::Decode)?;
        chars.extend(piece.chars().map(|c| (c, index)));
        offset = token.bytes.end;
    }
    if offset != text.len() {
        return Err(Error::Decode);
    }
    let duration = seconds(samples, RATE);
    let time = |index: usize| {
        let token = tokens.get(index).ok_or(Error::Decode)?;
        Ok(std::time::Duration::from_millis(token.time_ms).as_secs_f64())
    };
    let mut words = Vec::new();
    let mut i = 0;
    while let Some((c, _)) = chars.get(i) {
        if c.is_whitespace() {
            i = i.saturating_add(1);
            continue;
        }
        if let Some(end) = skip_tag(&chars, i) {
            i = end;
            continue;
        }
        let start = i;
        while chars.get(i).is_some_and(|(c, _)| !c.is_whitespace()) && skip_tag(&chars, i).is_none()
        {
            i = i.saturating_add(1);
        }
        // Keep punctuation in the text, but a delayed punctuation token isn't speech.
        let word = chars.get(start..i).ok_or(Error::Decode)?;
        let spoken = |(c, _): &&(char, usize)| c.is_alphanumeric();
        let first = word.iter().find(spoken).or(word.first());
        let last = word.iter().rfind(spoken).or(word.last());
        let (Some(first), Some(last)) = (first, last) else {
            return Err(Error::Decode);
        };
        words.push(TimedWord {
            text: word.iter().map(|(c, _)| c).collect(),
            start_seconds: time(first.1)?.min(duration),
            end_seconds: (time(last.1)? + 0.040).min(duration),
            confidence: word_confidence(word, tokens, method),
        });
    }
    Ok(AsrResult {
        score: Score::of(tokens),
        ..AsrResult::from_words(words, None)
    })
}

// Count each emission once, even when it contains several letters or shares a frame.
fn word_confidence(
    word: &[(char, usize)],
    tokens: &[TokenEmission],
    method: ConfidenceMethod,
) -> Option<f32> {
    let mut sum = 0.;
    let mut count = 0_u32;
    for piece in word.chunk_by(|a, b| a.1 == b.1) {
        if !piece.iter().any(|(c, _)| c.is_alphanumeric()) {
            continue;
        }
        let token = piece.first().and_then(|(_, index)| tokens.get(*index))?;
        let score = f64::from(token.confidence);
        sum += match method {
            ConfidenceMethod::Arithmetic => score,
            ConfidenceMethod::Geometric if score == 0. => return Some(0.),
            ConfidenceMethod::Geometric => score.ln(),
        };
        count = count.saturating_add(1);
    }
    if count == 0 {
        return None;
    }
    let mean = sum / f64::from(count);
    Some(match method {
        ConfidenceMethod::Arithmetic => mean,
        ConfidenceMethod::Geometric => mean.exp(),
    } as f32)
}

/// Remove decoder-only silence before moving the reading onto the file clock.
pub(super) fn unpad(mut result: AsrResult, padding: usize, len: usize) -> AsrResult {
    let lead = seconds(padding, RATE);
    let duration = seconds(len, RATE);
    for word in &mut result.words {
        word.start_seconds = (word.start_seconds - lead).clamp(0., duration);
        word.end_seconds = (word.end_seconds - lead).clamp(0., duration);
    }
    result
}

pub(super) fn offset(words: &mut [TimedWord], samples: usize) {
    let base = seconds(samples, RATE);
    for word in words {
        word.start_seconds += base;
        word.end_seconds += base;
    }
}

fn skip_tag(chars: &[(char, usize)], start: usize) -> Option<usize> {
    let tail = chars.get(start..)?;
    let after = |i: usize| start.saturating_add(i).saturating_add(1);
    if tail.first()?.0 == '[' {
        return tail.iter().position(|&(c, _)| c == ']').map(after);
    }
    if tail.len() < 7
        || !tail
            .iter()
            .zip("speaker".chars())
            .all(|(&(a, _), b)| a.eq_ignore_ascii_case(&b))
    {
        return None;
    }
    let mut i = 7;
    let spaces = |i: &mut usize| {
        while tail.get(*i).is_some_and(|&(c, _)| c.is_whitespace()) {
            *i = i.saturating_add(1);
        }
    };
    spaces(&mut i);
    let begin = i;
    while tail.get(i).is_some_and(|&(c, _)| c.is_ascii_digit()) {
        i = i.saturating_add(1);
    }
    if i == begin {
        return None;
    }
    spaces(&mut i);
    tail.get(i).filter(|&&(c, _)| c == ':').map(|_| after(i))
}

#[test]
fn the_words_and_the_speech_of_the_lead_are_left_out() {
    let word = |text: &str, start_seconds, end_seconds| TimedWord {
        text: text.into(),
        start_seconds,
        end_seconds,
        confidence: None,
    };
    let words = vec![
        word("stare", 0.4, 0.9),
        word("słowo", 1.8, 2.1),
        word("nowe", 2.5, 3.0),
    ];
    let mut reading = AsrResult::from_words(words, None);
    reading.speech_spans_ms = Some(vec![300..900, 1700..2100, 2400..3100]);
    let (lead, pcm) = (vec![0.; 2000 * super::MS], vec![0.; 1500 * super::MS]);
    let reading = super::without_lead(reading, &lead, &pcm);
    assert_eq!(reading.text, "Nowe");
    assert_eq!(reading.words, [word("Nowe", 0.5, 1.0)]);
    assert_eq!(reading.speech_spans_ms, Some(vec![0..100, 400..1100]));
}

#[test]
fn a_reading_that_lost_words_after_the_lead_is_not_enough() {
    assert!(super::covers(
        "to jest cały tekst",
        "to jest cały tekst teraz"
    ));
    assert!(!super::covers("to jest", "to jest cały tekst"));
    assert!(!super::covers("", "tekst"));
    assert!(!super::covers("tekst", ""));
    // The final text writes these sounds as fewer words.
    assert!(super::covers("Teraz zrób commit.", "Teraz zrób co mi t"));
    assert!(super::covers(
        "Mam 25 lat i dom",
        "Mam dwadzieścia pięć lat i dom"
    ));
    assert!(!super::covers("Zrób commit.", "Zrób commit i push na main"));
}

#[test]
fn utf8_pieces_spaces_and_late_punctuation_keep_the_emission_clock() {
    let mut text = String::new();
    let mut tokens = Vec::new();
    for (piece, time_ms, confidence) in [
        ("[noise] Speaker 2: ", 0, 0.),
        ("D", 120, 0.125),
        ("zie", 240, 1.),
        ("ń", 320, 1.),
        (" ", 400, 0.),
        ("dobry", 520, 0.8),
        (",", 1200, 0.),
        (" już", 1600, 0.7),
        ("!", 1600, 0.),
    ] {
        let start = text.len();
        text.push_str(piece);
        tokens.push(TokenEmission {
            id: 1,
            bytes: start..text.len(),
            time_ms,
            confidence,
        });
    }
    let decode = |method| from_tokens(&text, &tokens, 1620 * super::MS, method).unwrap();
    let result = decode(ConfidenceMethod::default());
    assert_eq!(result.text, "Dzień dobry, już!");
    assert_eq!(result.words[0].start_seconds, 0.12);
    assert_eq!(result.words[0].end_seconds, 0.36);
    assert_eq!(result.words[1].end_seconds, 0.56);
    assert_eq!(result.words[2].end_seconds, 1.62);
    assert_eq!(result.segments().len(), 2);
    assert_eq!(result.words[0].confidence, Some(0.5));
    assert_eq!(result.words[1].confidence, Some(0.8));
    assert_eq!(result.words[2].confidence, Some(0.7));
    let arithmetic = decode(ConfidenceMethod::Arithmetic);
    assert_eq!(arithmetic.words[0].confidence, Some((0.125 + 1. + 1.) / 3.));
    assert_eq!(arithmetic.segments(), result.segments());
}

#[test]
fn separate_emissions_on_one_frame_keep_zero_scores_and_skip_punctuation() {
    let tokens = [0., 0.8, 0.1]
        .into_iter()
        .enumerate()
        .map(|(i, confidence)| TokenEmission {
            id: 1,
            bytes: i..i + 1,
            time_ms: 0,
            confidence,
        })
        .collect::<Vec<_>>();
    for (method, expected) in [
        (ConfidenceMethod::Geometric, 0.),
        (ConfidenceMethod::Arithmetic, 0.4),
    ] {
        let row = from_tokens("aa!", &tokens, RATE as usize, method).unwrap();
        assert_eq!(row.words[0].confidence, Some(expected));
        let row = from_tokens("...", &tokens, RATE as usize, method).unwrap();
        assert_eq!(row.words[0].confidence, None);
    }
}
