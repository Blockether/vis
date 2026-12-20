//! GigaAM tokens cover UTF-8 byte ranges and one 40 ms encoder frame.
use super::{RATE, seconds};
use crate::{AsrResult, TimedWord};
use vis_inference_c::{Error, TokenEmission};

pub(super) fn from_tokens(
    text: &str,
    tokens: &[TokenEmission],
    samples: usize,
) -> Result<AsrResult, Error> {
    let mut chars = Vec::with_capacity(text.len());
    let mut offset = 0;
    for token in tokens {
        if token.bytes.start != offset {
            return Err(Error::Decode);
        }
        let piece = text.get(token.bytes.clone()).ok_or(Error::Decode)?;
        let time = token.time_ms as f64 / 1000.;
        chars.extend(piece.chars().map(|c| (c, time)));
        offset = token.bytes.end;
    }
    if offset != text.len() {
        return Err(Error::Decode);
    }
    let duration = seconds(samples, RATE);
    let mut words = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        if chars[i].0.is_whitespace() {
            i += 1;
            continue;
        }
        if let Some(end) = skip_tag(&chars, i) {
            i = end;
            continue;
        }
        let start = i;
        while i < chars.len() && !chars[i].0.is_whitespace() && skip_tag(&chars, i).is_none() {
            i += 1;
        }
        // Keep punctuation in the text, but a delayed punctuation token isn't speech.
        let word = &chars[start..i];
        let first = word
            .iter()
            .find(|(c, _)| c.is_alphanumeric())
            .unwrap_or(&word[0]);
        let last = word
            .iter()
            .rfind(|(c, _)| c.is_alphanumeric())
            .unwrap_or(&word[word.len() - 1]);
        words.push(TimedWord {
            text: word.iter().map(|(c, _)| c).collect(),
            start_seconds: first.1.min(duration),
            end_seconds: (last.1 + 0.040).min(duration),
            confidence: None,
        });
    }
    Ok(AsrResult::from_words(words, None))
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

fn skip_tag(chars: &[(char, f64)], start: usize) -> Option<usize> {
    if chars[start].0 == '[' {
        return chars[start + 1..]
            .iter()
            .position(|&(c, _)| c == ']')
            .map(|i| start + i + 2);
    }
    let tail = &chars[start..];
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
            *i += 1;
        }
    };
    spaces(&mut i);
    let begin = i;
    while tail.get(i).is_some_and(|&(c, _)| c.is_ascii_digit()) {
        i += 1;
    }
    if i == begin {
        return None;
    }
    spaces(&mut i);
    tail.get(i)
        .filter(|&&(c, _)| c == ':')
        .map(|_| start + i + 1)
}

#[test]
fn utf8_pieces_spaces_and_late_punctuation_keep_the_emission_clock() {
    let mut text = String::new();
    let mut tokens = Vec::new();
    for (piece, time_ms) in [
        ("[noise] Speaker 2: ", 0),
        ("D", 120),
        ("zie", 240),
        ("ń", 320),
        (" ", 400),
        ("dobry", 520),
        (",", 1200),
        (" już", 1600),
        ("!", 1600),
    ] {
        let start = text.len();
        text.push_str(piece);
        tokens.push(TokenEmission {
            id: 1,
            bytes: start..text.len(),
            time_ms,
            confidence: 0.9,
        });
    }
    let result = from_tokens(&text, &tokens, 1620 * super::MS).unwrap();
    assert_eq!(result.text, "Dzień dobry, już!");
    assert_eq!(result.words[0].start_seconds, 0.12);
    assert_eq!(result.words[0].end_seconds, 0.36);
    assert_eq!(result.words[1].end_seconds, 0.56);
    assert_eq!(result.words[2].end_seconds, 1.62);
    assert_eq!(result.segments().len(), 2);
}
