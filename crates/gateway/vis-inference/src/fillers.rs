//! Filler rules for one recognition window in clean mode.
use crate::{TimedWord, live_language, transcript};

const COMMON: &[&str] = &["uh", "umm", "uhh"];
const POLISH: &[&str] = &["hm", "hmm", "yyy", "eee", "ymm"];
const ENGLISH: &[&str] = &["um", "erm"];

fn matches(word: &str, list: &[&str]) -> bool {
    let key = word.trim_matches(|c: char| !c.is_alphanumeric());
    list.iter().any(|filler| key.eq_ignore_ascii_case(filler))
}

fn detect(words: &[TimedWord]) -> Option<String> {
    let candidate = |w: &TimedWord| matches(&w.text, POLISH) || matches(&w.text, ENGLISH);
    if !words.iter().any(candidate) {
        return None;
    }
    live_language::confident(&transcript::text(words))
}

pub(crate) fn remove(words: &mut Vec<TimedWord>, language: Option<&str>) {
    let detected = match language {
        None | Some("auto") => detect(words),
        _ => None,
    };
    let local = match detected.as_deref().or(language) {
        Some("pl") => POLISH,
        Some("en") => ENGLISH,
        _ => &[],
    };
    words.retain(|word| {
        !word.text.trim().is_empty() && !matches(&word.text, COMMON) && !matches(&word.text, local)
    });
}
