//! Speech recognition with GigaAM Multilingual v2 in the C engine (`vis-inference-c`).
//!
//! One model serves both modes: files decode whole windows split at pauses; live audio decodes in 320 ms chunks
//! for partial text, and the final text of an utterance decodes it again with full context.

mod boundary;
mod recording;
mod timing;
pub use recording::Recording;

use std::{borrow::Cow, path::Path};

use crate::{AsrResult, ConfidenceMethod, TimedWord, TranscriptMode};

type DecodeResult = Result<AsrResult, vis_inference_c::Error>;

pub(crate) const ENGINE: &str = "gigaam-local";
pub(crate) const ASSET: &str = "gigaam-multilingual-v2-q8";
pub(crate) const FILE: &str = "gigaam-multilingual-v2.q8.tstt";
pub(crate) const RATE: u32 = vis_inference_c::SAMPLE_RATE;
/// Live audio arrives at the voice wire rate (`contract/schema/voice.json`).
pub(crate) const LIVE_RATE: u32 = 24_000;
pub(crate) const LIVE_CHUNK_MS: u32 = 320;
/// Offline retries use the wider context and alignment they were tuned for.
const RETRY_CHUNK_MS: u32 = 640;
/// Longest window of one full-context decode; attention cost grows with its square.
const WINDOW_S: u16 = 20;
const MARGIN: usize = 300 * MS;
const MS: usize = vis_inference_c::VAD_HOP / 10;

fn window_samples() -> usize {
    usize::from(WINDOW_S).saturating_mul(1000 * MS)
}

fn threads() -> usize {
    std::thread::available_parallelism().map_or(1, |n| n.get().min(4))
}

pub(crate) struct Model(vis_inference_c::Model);

pub(crate) enum Language<'a> {
    /// Decode in auto mode and use the session language only for retries.
    Hint(&'a str),
    /// Use the caller's language for every window and retry.
    Selected(&'a str),
}

#[derive(Clone, Copy)]
pub(crate) struct Final<'a> {
    pub(crate) mode: TranscriptMode,
    pub(crate) confidence_method: ConfidenceMethod,
    pub(crate) lexicon: &'a crate::lexicon::Lexicon,
    pub(crate) speech: &'a dyn Fn(&[f32]) -> crate::regions::Regions,
}

pub(crate) struct Stream {
    inner: vis_inference_c::Stream,
    language: Option<String>,
    /// Shares the weights; decodes the whole utterance at the end.
    model: vis_inference_c::Model,
    /// The utterance at `RATE`, kept for that final decode.
    pcm: Vec<f32>,
    resampler: Resampler,
    received: usize,
    revision: u32,
}

fn failed(err: vis_inference_c::Error) -> String {
    err.to_string()
}

impl Model {
    pub(crate) fn open(dir: &Path) -> Result<Self, String> {
        let model = vis_inference_c::Model::open(&dir.join(FILE)).map_err(failed)?;
        model.set_threads(threads()).map_err(failed)?;
        Ok(Self(model))
    }

    /// Touch the mapped weights on a disposable stream. The last mel frame
    /// spans 20 ms at a 10 ms hop, so one window needs 10 ms extra.
    pub(crate) fn warm_dictation(&self) -> Result<(), String> {
        let mut stream = self.0.stream(LIVE_CHUNK_MS, threads()).map_err(failed)?;
        stream
            .feed(&[0.0; (LIVE_CHUNK_MS as usize + 10) * MS])
            .map_err(failed)?;
        Ok(())
    }

    pub(crate) fn dictation(
        &mut self,
        hint: Option<&str>,
    ) -> Result<vis_inference_c::Stream, String> {
        self.0.set_language(hint).map_err(failed)?;
        self.0.stream(LIVE_CHUNK_MS, threads()).map_err(failed)
    }

    /// Opens a live stream. `language` is a code the model knows; `None` detects it.
    pub(crate) fn start(&mut self, language: Option<&str>) -> Result<Stream, String> {
        self.0.set_language(language).map_err(failed)?;
        Ok(Stream {
            language: language.map(str::to_owned),
            inner: self.0.stream(LIVE_CHUNK_MS, threads()).map_err(failed)?,
            model: self.0.clone(),
            pcm: Vec::new(),
            resampler: Resampler::new(LIVE_RATE, RATE),
            received: 0,
            revision: 0,
        })
    }

    /// Read the synthetic audio without applying learned corrections.
    pub(crate) fn raw(&self, pcm: &[f32]) -> Option<String> {
        self.0.set_language(None).ok()?;
        self.0.transcribe(pcm, None).ok()
    }

    pub(crate) fn batch(
        &mut self,
        pcm: Recording<'_>,
        windows: &[std::ops::Range<usize>],
        context: Final<'_>,
        language: Option<Language<'_>>,
        report: &mut impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let (selected, hint) = match language {
            Some(Language::Selected(code)) => (Some(code), None),
            Some(Language::Hint(code)) => (None, Some(code)),
            None => (None, None),
        };
        self.0.set_language(selected).map_err(failed)?;
        let method = context.confidence_method;
        let aligned = |part: &[f32], language: &str, offset| {
            aligned_stream(&self.0, part, method, language, offset)
        };
        let mut opening = true;
        decode(
            pcm,
            windows,
            selected,
            context,
            |part| {
                let primary = recognize(&self.0, part, method)?;
                if std::mem::take(&mut opening)
                    && let Some(language) = hint
                    && part.len() <= 6000 * MS
                    && onset_ms(part) >= RETRY_CHUNK_MS as usize
                    && crate::live_language::confident(&primary.text)
                        .is_none_or(|lang| lang == language)
                    && let Ok(candidate) = aligned(part, language, RETRY_CHUNK_MS as usize / 2)
                    && crate::live_language::confident(&candidate.text).as_deref() == Some(language)
                    && (prefer_aligned_reading(&primary.text, &candidate.text, true)
                        || confirmed_extension(&primary.text, &candidate.text, || {
                            aligned(part, language, RETRY_CHUNK_MS as usize * 3 / 4)
                                .ok()
                                .map(|r| r.text)
                        }))
                {
                    return Ok(candidate);
                }
                if let Some(language) = hint
                    && part.len() <= 6000 * MS
                    && retry_language(&primary.text, language)
                {
                    self.0.set_language(Some(language))?;
                    let candidate = recognize(&self.0, part, method);
                    self.0.set_language(None)?;
                    if let Ok(reading) = candidate
                        && prefer_reading(&primary.text, &reading.text, language)
                    {
                        return Ok(reading);
                    }
                }
                Ok(primary)
            },
            |part| {
                let auto = stream_reading(&self.0, part, method)?;
                if let Some(language) = hint
                    && part.len() <= 6000 * MS
                    && let Ok(candidate) = aligned(part, language, 80)
                    && crate::live_language::confident(&candidate.text).as_deref() == Some(language)
                    && prefer_aligned_reading(&auto.text, &candidate.text, false)
                {
                    return Ok(candidate);
                }
                Ok(auto)
            },
            report,
        )
    }
}

fn onset_ms(part: &[f32]) -> usize {
    part.iter()
        .position(|v| v.abs() >= 0.025)
        .unwrap_or(part.len())
        / MS
}

// Shift only the decoder clock. Keep all samples, including soft consonants.
// A long lead-in puts speech near the middle of a chunk. For tight cuts
// leave the decoder more right context in the first chunk.
fn aligned_stream(
    model: &vis_inference_c::Model,
    part: &[f32],
    method: ConfidenceMethod,
    language: &str,
    offset: usize,
) -> DecodeResult {
    let chunk = RETRY_CHUNK_MS as usize;
    let padding = (offset + chunk - onset_ms(part) % chunk) % chunk;
    let mut aligned = vec![0.; padding * MS];
    aligned.extend_from_slice(part);
    model.set_language(Some(language))?;
    let result = stream_reading(model, &aligned, method);
    model.set_language(None)?;
    result.map(|reading| timing::unpad(reading, padding * MS, part.len()))
}

// A truncated opening has too few words for a shared suffix. Require
// two matching words and the same text at a second frame alignment.
fn confirmed_extension(
    primary: &str,
    candidate: &str,
    retry: impl FnOnce() -> Option<String>,
) -> bool {
    let prefix: Vec<_> = words(primary).collect();
    let full: Vec<_> = words(candidate).collect();
    prefix.len() >= 2
        && full.len() >= prefix.len() + 2
        && full.first() == prefix.first()
        && prefix[1..].iter().any(|w| full[1..].contains(w))
        && !primary.contains(['"', '«', '„', '`'])
        && !primary.contains(char::is_numeric)
        && !candidate.contains(char::is_numeric)
        && !prefix
            .windows(2)
            .any(|w| w[0].to_lowercase() == w[1].to_lowercase())
        && retry().is_some_and(|text| words(&text).collect::<String>() == full.concat())
}

// Allow different word boundaries near the onset, but require agreement
// on a run of words beyond it. Keep numbers, quotes and repetitions intact.
fn prefer_aligned_reading(primary: &str, candidate: &str, opening: bool) -> bool {
    let original = primary.to_lowercase();
    let reading = candidate.to_lowercase();
    let before: Vec<_> = words(&original).collect();
    let after: Vec<_> = words(&reading).collect();
    if primary.is_empty() {
        return after.len() >= 3;
    }
    // The same sounds can have different word boundaries.
    let agreement = if opening {
        before.windows(4).skip(1).any(|run| {
            let phrase = run.concat();
            (3..=5).any(|n| after.windows(n).skip(1).any(|span| span.concat() == phrase))
        })
    } else {
        after.windows(5).any(|tail| before.ends_with(tail))
    };
    (!opening
        || (before.first() == after.first()
            && after.len() + 1 >= before.len()
            && after.concat().chars().count() > before.concat().chars().count()))
        && !primary.contains(['"', '«', '„', '`'])
        && before
            .iter()
            .filter(|w| w.contains(char::is_numeric))
            .eq(after.iter().filter(|w| w.contains(char::is_numeric)))
        && after.len().abs_diff(before.len()) <= 4
        && agreement
        && before
            .windows(2)
            .filter(|w| w[0] == w[1])
            .all(|w| after.windows(2).any(|a| a == w))
}

// A short Latin-script utterance can be decoded entirely in Cyrillic.
// Mixed scripts, quotations and clear language switches stay in auto mode.
fn retry_language(primary: &str, language: &str) -> bool {
    matches!(
        language,
        "de" | "en" | "es" | "fr" | "it" | "nl" | "pl" | "pt" | "ro"
    ) && !primary.contains(['"', '«', '„', '`'])
        && primary
            .chars()
            .any(|c| ('\u{400}'..='\u{4ff}').contains(&c))
        && !primary
            .chars()
            .any(|c| c.is_alphabetic() && !('\u{400}'..='\u{4ff}').contains(&c))
        && crate::live_language::confident(primary).is_none()
}

fn prefer_reading(primary: &str, candidate: &str, language: &str) -> bool {
    words(primary).count() == words(candidate).count()
        && words(primary)
            .filter(|w| w.contains(char::is_numeric))
            .eq(words(candidate).filter(|w| w.contains(char::is_numeric)))
        && crate::live_language::confident(candidate).as_deref() == Some(language)
}

/// Only accept an isolated, sound-aligned reading. A language guess alone
/// cannot distinguish an ASR mistake from a quotation or a language switch.
fn polish_reading(primary: &str, alternative: &str) -> bool {
    if alternative.is_empty()
        || alternative == primary
        || alternative.contains('`')
        || primary.contains(['"', '«', '„', '`'])
    {
        return false;
    }
    let mut other = alternative.split_whitespace();
    let mut changed: usize = 0;
    let mut context: usize = 0;
    let mut closed = false;
    for word in primary.split_whitespace() {
        let Some(next) = other.next() else {
            return false;
        };
        if word == next {
            closed |= changed > 0;
            context =
                context.saturating_add(usize::from(word.chars().any(|c| c.is_ascii_alphabetic())));
        } else if !closed && same_sound(word, next) {
            changed = changed.saturating_add(1);
        } else {
            return false;
        }
    }
    other.next().is_none()
        && context >= 5
        && (2..=3).contains(&changed)
        && crate::live_language::detect(primary).as_deref() == Some("pl")
        && crate::live_language::detect(alternative).as_deref() == Some("pl")
}

/// Deliberately partial: only check a decoder candidate, never invent a word.
fn same_sound(word: &str, mut latin: &str) -> bool {
    for c in word.chars() {
        let sound = match c {
            'а' => "a",
            'б' => "b",
            'в' => "w",
            'г' => "g",
            'д' => "d",
            'е' => "e",
            'з' => "z",
            'и' => "i",
            'к' => "k",
            'л' => "l",
            'м' => "m",
            'н' => "n",
            'о' => "o",
            'п' => "p",
            'р' => "r",
            'с' => "s",
            'т' => "t",
            'у' => "u",
            'ф' => "f",
            'х' => "ch",
            'ы' => "y",
            'ш' => "sz",
            'ч' => "cz",
            'ц' => "c",
            _ => return false,
        };
        let Some(rest) = latin.strip_prefix(sound) else {
            return false;
        };
        latin = rest;
    }
    latin.is_empty()
}

fn recognize(
    model: &vis_inference_c::Model,
    pcm: &[f32],
    method: ConfidenceMethod,
) -> DecodeResult {
    let (primary, alternative) = model.transcribe_auto(pcm)?;
    let reading = if polish_reading(&primary.text, &alternative.text) {
        alternative
    } else {
        primary
    };
    timing::from_tokens(&reading.text, &reading.tokens, pcm.len(), method)
}

fn words(text: &str) -> impl Iterator<Item = &str> {
    text.split(|c: char| !c.is_alphanumeric())
        .filter(|w| !w.is_empty())
}

// A short last breath can change the reading of a fast sentence before
// it. Locate the first 300 ms pause with less than a second of speech left.
fn before_short_tail(pcm: &[f32]) -> Option<&[f32]> {
    if !(2300 * MS..=6000 * MS).contains(&pcm.len()) {
        return None;
    }
    let frame = 20 * MS;
    let energy = |part: &[f32]| part.iter().map(|x| x * x).sum::<f32>();
    let quiet = energy(pcm) * 0.01 * frame as f32 / pcm.len() as f32;
    let mut run = 0;
    for (i, part) in pcm.chunks_exact(frame).enumerate() {
        run = if energy(part) <= quiet { run + 1 } else { 0 };
        if run == 15 && i >= 107 {
            let tail = pcm[(i + 1) * frame..]
                .chunks_exact(frame)
                .filter(|chunk| energy(chunk) > quiet)
                .take(50)
                .count();
            if (1..50).contains(&tail) {
                return Some(&pcm[..(i - 7) * frame]);
            }
        }
    }
    None
}

// A complete preview can expose a truncated final. Shift its frame boundaries
// once, using the same PCM. Keep the original unless two preview words agree.
pub(crate) fn recover_short_final(
    preview: &str,
    text: &str,
    pcm: &[f32],
    mut retry: impl FnMut(&[f32]) -> Option<AsrResult>,
) -> Option<AsrResult> {
    // A preview can stop mid-word yet still contain a whole clause that
    // precedes the final. Compare the overlap before applying the length gate.
    let tokens = |s: &str| words(s).map(str::to_lowercase).collect::<Vec<_>>();
    let live = tokens(preview);
    let complete = tokens(text);
    let count = complete.len();
    let seen = live.len();
    if count >= 4
        && let Some(missing) = live.windows(4).position(|run| complete.starts_with(run))
        && missing >= 2
    {
        // Keep a quiet margin and align the onset to the same phase of the
        // decoder's frame cycle regardless of the capture start time.
        let chunk = RETRY_CHUNK_MS as usize;
        let margin = chunk + 416 - onset_ms(pcm) % chunk;
        let mut shifted = vec![0.; margin * MS];
        shifted.extend_from_slice(pcm);
        let alternative = timing::unpad(retry(&shifted)?, margin * MS, pcm.len());
        let candidate = tokens(&alternative.text);
        return (candidate.len() == count + missing
            && candidate.ends_with(&complete)
            && candidate[..missing]
                .iter()
                .zip(&live)
                .filter(|(a, b)| a == b)
                .count()
                >= 2
            && candidate[..missing]
                .iter()
                .filter(|w| w.contains(char::is_numeric))
                .eq(live[..missing]
                    .iter()
                    .filter(|w| w.contains(char::is_numeric))))
        .then_some(alternative);
    }
    if let Some(prefix) = before_short_tail(pcm) {
        // Never substitute a prefix for the full reading. The only allowed
        // change here is a single adjacent repetition of an existing word.
        if count * 350 * MS >= prefix.len()
            && !adds_repeat(preview, text)
            && let Some(candidate) = retry(prefix)
            && adds_repeat(text, &candidate.text)
        {
            return Some(candidate);
        }
        // A truncated final needs independent support from the preview.
        if seen >= count + 2 && seen * 2 >= count * 3 {
            let mut padded = vec![0.; 500 * MS];
            padded.extend_from_slice(prefix);
            if let Some(candidate) = retry(&padded) {
                let restored = tokens(&candidate.text);
                if restored.len() >= seen
                    && restored.starts_with(&live[..2])
                    && complete
                        .iter()
                        .filter(|w| w.contains(char::is_numeric))
                        .eq(restored.iter().filter(|w| w.contains(char::is_numeric)))
                    && live.iter().filter(|w| restored.contains(w)).count() * 3 >= seen * 2
                {
                    return Some(timing::unpad(candidate, 500 * MS, prefix.len()));
                }
            }
        }
    }
    if seen < count + 2 || seen * 2 < count * 3 {
        return None;
    }
    let mut shifted = vec![0.; 500 * MS];
    shifted.extend_from_slice(pcm);
    let alternative = timing::unpad(retry(&shifted)?, 500 * MS, pcm.len());
    let candidate: std::collections::HashSet<_> =
        words(&alternative.text).map(str::to_lowercase).collect();
    let shared: std::collections::HashSet<_> = words(preview)
        .map(str::to_lowercase)
        .filter(|w| candidate.contains(w))
        .collect();
    (words(&alternative.text).count() >= count + 2 && shared.len() >= 2).then_some(alternative)
}

fn recovered(original: &str, candidate: &str) -> bool {
    let before = words(original).count();
    // Spelling out a route number (403 -> four zero three) is not new speech.
    let after: std::collections::HashSet<_> = words(candidate).map(str::to_lowercase).collect();
    let extra = words(original)
        .filter(|w| w.bytes().all(|b| b.is_ascii_digit()))
        .filter(|w| !after.contains(*w))
        .map(|w| w.len().saturating_sub(1))
        .sum::<usize>();
    if words(candidate).count() < before.saturating_add(extra).saturating_add(3) {
        return false;
    }
    words(original)
        .filter(|w| after.contains(&w.to_lowercase()))
        .count()
        >= before.div_ceil(2)
}

/// A speaker change can leave a fluent but incomplete transcript. Only retry
/// sparse split windows, and keep the original clock and the first reading on failure.
fn retry_sparse(
    part: &[f32],
    regions: &crate::regions::Regions,
    transcribe: &mut impl FnMut(&[f32]) -> DecodeResult,
) -> DecodeResult {
    let cuts = regions.retry_cuts(part.len());
    let peak = part.iter().fold(0.0_f32, |v, x| v.max(x.abs()));
    let audio = if peak > 0. && peak < 0.1 {
        Cow::Owned(part.iter().map(|x| (x / peak) * 0.3).collect())
    } else {
        Cow::Borrowed(part)
    };
    if cuts.is_empty() {
        let room = window_samples().saturating_sub(part.len());
        let mut shifted = vec![0.; room.min(100 * MS)];
        shifted.extend_from_slice(&audio);
        return transcribe(&shifted).map(|r| timing::unpad(r, room.min(100 * MS), part.len()));
    }
    let mut start = 0;
    let mut readings = Vec::new();
    for end in cuts.into_iter().chain([part.len()]) {
        let span = audio
            .get(start..end)
            .ok_or(vis_inference_c::Error::Audio("invalid retry window"))?;
        let mut reading = transcribe(span)?;
        timing::offset(&mut reading.words, start);
        readings.extend(reading.words);
        start = end;
    }
    Ok(AsrResult::from_words(readings, None))
}

// Full-context recognition can return only blanks even with several seconds
// of clear speech. The streaming decoder uses a different attention window.
fn stream_reading(
    model: &vis_inference_c::Model,
    part: &[f32],
    method: ConfidenceMethod,
) -> DecodeResult {
    let mut stream = model.stream(RETRY_CHUNK_MS, threads())?;
    for frame in part.chunks(20 * MS) {
        stream.feed(frame)?;
    }
    stream.finish()?;
    timing::from_tokens(stream.text(), stream.tokens(), part.len(), method)
}

// A fast repetition can collapse into one word at a particular frame boundary.
// Only accept a single adjacent repeat confirmed at two different alignments.
fn adds_repeat(original: &str, candidate: &str) -> bool {
    let before: Vec<_> = words(original).collect();
    let after: Vec<_> = words(candidate).collect();
    after.len() == before.len() + 1
        && after.windows(2).enumerate().any(|(i, pair)| {
            pair[0] == pair[1]
                && pair[0].chars().count() >= 3
                && pair[0].chars().all(char::is_alphabetic)
                && before.get(i.wrapping_sub(1)) != Some(&pair[0])
                && before.get(i + 1) != Some(&pair[0])
                && before[..i] == after[..i]
                && before[i..] == after[i + 1..]
        })
}

fn check_fast_phrase(
    part: &[f32],
    text: &str,
    transcribe: &mut impl FnMut(&[f32]) -> DecodeResult,
) -> Option<AsrResult> {
    // Bound the extra work to short, fast finals. Never delay a stream update.
    if !(1000 * MS..=6000 * MS).contains(&part.len()) || words(text).count() * 350 * MS < part.len()
    {
        return None;
    }
    let mut shifted = vec![0.; MARGIN];
    shifted.extend_from_slice(part);
    let candidate = transcribe(&shifted[MARGIN - 120 * MS..]).ok()?;
    if !adds_repeat(text, &candidate.text) {
        return None;
    }
    let confirmation = transcribe(&shifted).ok()?;
    if words(&candidate.text).eq(words(&confirmation.text)) {
        return Some(timing::unpad(candidate, 120 * MS, part.len()));
    }
    // Only break a tie if the second pass agreed with the original reading.
    if !words(text).eq(words(&confirmation.text)) {
        return None;
    }
    let tie_break = transcribe(&shifted[MARGIN - 240 * MS..]).ok()?;
    words(&candidate.text)
        .eq(words(&tie_break.text))
        .then(|| timing::unpad(candidate, 120 * MS, part.len()))
}

fn decode_part(
    part: &[f32],
    split: bool,
    context: Final<'_>,
    transcribe: &mut impl FnMut(&[f32]) -> DecodeResult,
    stream: &mut impl FnMut(&[f32]) -> DecodeResult,
) -> Result<AsrResult, String> {
    let mut reading = transcribe(part).map_err(failed)?;
    // A tight cut can yield only blanks. Try one quiet margin on each side,
    // but never send that padding to the transcript clock or the live stream.
    let retry_limit = if split {
        window_samples().saturating_sub(2 * MARGIN)
    } else {
        5000 * MS
    };
    let blank = reading.text.trim().is_empty() && part.len() <= retry_limit;
    let sparse = |samples, text: &str| {
        samples > (1500 * MS).max(words(text).count().saturating_mul(450 * MS))
    };
    if reading.text.trim().is_empty() || (split && sparse(part.len(), &reading.text)) {
        let regions = (context.speech)(part);
        if blank && regions.voiced > 0 {
            let mut padded = vec![0.; MARGIN];
            padded.extend_from_slice(part);
            padded.extend(std::iter::repeat_n(0., MARGIN));
            reading = timing::unpad(transcribe(&padded).map_err(failed)?, MARGIN, part.len());
        }
        if split
            && sparse(regions.voiced, &reading.text)
            && let Ok(candidate) = retry_sparse(part, &regions, transcribe)
            && recovered(&reading.text, &candidate.text)
        {
            reading = candidate;
        }
        if reading.text.trim().is_empty() && regions.voiced >= 500 * MS {
            reading = stream(part).map_err(failed)?;
        }
    } else if let Some(candidate) = check_fast_phrase(part, &reading.text, transcribe) {
        reading = candidate;
    }
    Ok(reading)
}

/// Decodes whole windows split at pauses, reporting percent done.
fn decode(
    mut pcm: Recording<'_>,
    windows: &[std::ops::Range<usize>],
    language: Option<&str>,
    context: Final<'_>,
    mut transcribe: impl FnMut(&[f32]) -> DecodeResult,
    mut stream: impl FnMut(&[f32]) -> DecodeResult,
    report: &mut impl FnMut(u32),
) -> Result<AsrResult, String> {
    let mut spans = Vec::new();
    for window in windows {
        let parts = pcm.split(window.clone())?;
        let split = parts.len() > 1;
        for part in parts {
            let boundary = (part.start != window.start).then_some(window);
            spans.push((part, split, boundary));
        }
    }
    let mut chunks: Vec<Vec<TimedWord>> = Vec::with_capacity(spans.len());
    for (index, (span, split, boundary)) in spans.iter().enumerate() {
        let part = pcm.read(span.clone())?;
        let mut words = decode_part(part, *split, context, &mut transcribe, &mut stream)?.words;
        timing::offset(&mut words, span.start);
        if let Some(window) = boundary
            && let Some(left) = chunks.last_mut()
        {
            let start = span.start.saturating_sub(3000 * MS).max(window.start);
            let end = (span.start + 3000 * MS).min(window.end);
            let audio = pcm.read(start..end)?;
            boundary::repair(
                audio,
                start,
                span.start - start,
                left,
                &mut words,
                context,
                &mut transcribe,
            );
        }
        chunks.push(words);
        let done = index
            .saturating_add(1)
            .saturating_mul(100)
            .checked_div(spans.len());
        report(
            done.and_then(|n| u32::try_from(n).ok())
                .unwrap_or(99)
                .min(99),
        );
    }
    Ok(AsrResult::from_windows(
        chunks,
        context.mode,
        language,
        context.lexicon,
    ))
}

impl Stream {
    /// Feeds live audio at `LIVE_RATE`; returns the whole text and its revision when new text appears.
    pub(crate) fn feed(
        &mut self,
        samples: &[f32],
        offset: usize,
    ) -> Result<Option<(String, u32)>, String> {
        if offset != self.received || !samples.iter().all(|n| n.is_finite()) {
            return Err("Invalid speech offset or samples".into());
        }
        let pcm = self.resampler.push(samples);
        let new = self.inner.feed(&pcm).map_err(failed)?;
        self.pcm.extend_from_slice(&pcm);
        self.received = self.received.saturating_add(samples.len());
        if new.is_empty() {
            return Ok(None);
        }
        self.revision = self.revision.saturating_add(1);
        Ok(Some((self.inner.text().trim().to_owned(), self.revision)))
    }

    /// Decode the whole utterance again with full context.
    pub(crate) fn finish(mut self, context: Final<'_>) -> Result<AsrResult, String> {
        self.pcm.extend(self.resampler.flush());
        decode(
            Recording::pcm(&self.pcm),
            std::slice::from_ref(&(0..self.pcm.len())),
            self.language.as_deref(),
            context,
            |part| recognize(&self.model, part, context.confidence_method),
            |part| stream_reading(&self.model, part, context.confidence_method),
            &mut |_| {},
        )
    }
}

/// Sample count as seconds; a live stream stays far below `u32::MAX` samples.
fn seconds(samples: usize, rate: u32) -> f64 {
    f64::from(u32::try_from(samples).unwrap_or(u32::MAX)) / f64::from(rate)
}

/// Windowed-sinc resampler for audio that arrives in pieces. It keeps the input it still needs, so piece
/// edges give the same output as one whole call.
pub(crate) struct Resampler {
    ratio: f64,
    cutoff: f64,
    width: f64,
    /// Input samples from absolute index `base`.
    buf: Vec<f32>,
    base: usize,
    /// Index of the next output sample.
    produced: usize,
}

impl Resampler {
    pub(crate) fn new(from: u32, to: u32) -> Self {
        let ratio = f64::from(to) / f64::from(from);
        let cutoff = ratio.min(1.0);
        Self {
            ratio,
            cutoff,
            width: 16.0 / cutoff,
            buf: Vec::new(),
            base: 0,
            produced: 0,
        }
    }

    fn end(&self, input: &[f32]) -> f64 {
        (self.base + input.len()) as f64
    }

    fn sample(&self, input: &[f32], t: f64) -> f32 {
        let end = self.base + input.len();
        let lo = ((t - self.width).ceil().max(0.0) as usize).max(self.base);
        let hi = ((t + self.width).floor() as usize + 1).min(end);
        (lo..hi)
            .map(|j| {
                let d = j as f64 - t;
                let x = std::f64::consts::PI * self.cutoff * d;
                let sinc = if x == 0.0 { 1.0 } else { x.sin() / x };
                let w = 0.5 + 0.5 * (std::f64::consts::PI * d / self.width).cos();
                f64::from(input[j - self.base]) * self.cutoff * sinc * w
            })
            .sum::<f64>() as f32
    }

    fn samples(&self, input: &[f32], limit: f64) -> Vec<f32> {
        let mut out = Vec::new();
        for index in self.produced.. {
            let t = index as f64 / self.ratio;
            if t >= limit {
                break;
            }
            out.push(self.sample(input, t));
        }
        out
    }

    fn drain(&mut self, limit: f64) -> Vec<f32> {
        let out = self.samples(&self.buf, limit);
        self.produced += out.len();
        let keep = ((self.produced as f64 / self.ratio - self.width)
            .floor()
            .max(0.0) as usize)
            .max(self.base);
        self.buf.drain(..(keep - self.base).min(self.buf.len()));
        self.base = keep;
        out
    }

    /// Adds input and returns every output sample whose window is complete.
    pub(crate) fn push(&mut self, input: &[f32]) -> Vec<f32> {
        if self.ratio == 1.0 {
            return input.to_vec();
        }
        self.buf.extend_from_slice(input);
        self.drain(self.end(&self.buf) - self.width)
    }

    /// Returns the remaining output; the missing input after the end counts as silence.
    pub(crate) fn flush(&mut self) -> Vec<f32> {
        if self.ratio == 1.0 {
            return Vec::new();
        }
        self.drain(self.end(&self.buf))
    }
}

pub(crate) fn resample(pcm: Vec<f32>, rate: u32) -> Vec<f32> {
    resample_to(pcm, rate, RATE)
}

pub(crate) fn resample_to(pcm: Vec<f32>, rate: u32, target: u32) -> Vec<f32> {
    if rate == target {
        return pcm;
    }
    resample_whole(&pcm, rate, target)
}

/// Avoids copying a complete input into the streaming buffer.
fn resample_whole(pcm: &[f32], rate: u32, target: u32) -> Vec<f32> {
    let sampler = Resampler::new(rate, target);
    sampler.samples(pcm, sampler.end(pcm))
}

/// Borrow the original samples when the sink already accepts this rate.
pub(crate) fn resample_borrowed(pcm: &[f32], rate: u32, target: u32) -> Cow<'_, [f32]> {
    if rate == target {
        Cow::Borrowed(pcm)
    } else {
        Cow::Owned(resample_whole(pcm, rate, target))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn require_aligned_polish_without_drops_or_quotes() {
        let mixed = "Właśnie rozmawiamy на тых grupkach i wszystko działa bardzo dobrze.";
        let latin = mixed.replace("на тых", "na tych");
        assert!(polish_reading(mixed, &latin));
        for bad in [
            String::new(),
            latin.replace("na tych", ""),
            latin.replace("tych", "dniach"),
            latin.replace("dobrze", "źle"),
        ] {
            assert!(!polish_reading(mixed, &bad));
        }
        assert!(!polish_reading(
            &mixed.replace("на тых", "„на тых”"),
            &latin
        ));
        assert!(!polish_reading("на тых", "na tych"));
        assert!(!polish_reading(
            "This is a test with на тых words",
            "This is a test with na tych words"
        ));
    }

    fn context() -> Final<'static> {
        static LEXICON: std::sync::LazyLock<crate::lexicon::Lexicon> =
            std::sync::LazyLock::new(Default::default);
        Final {
            mode: TranscriptMode::Clean,
            confidence_method: ConfidenceMethod::default(),
            lexicon: &LEXICON,
            speech: &|pcm| {
                crate::regions::Regions::from_scores(
                    &[if pcm.iter().any(|&v| v != 0.) { 1. } else { 0. }; 5],
                )
            },
        }
    }

    fn reading(text: &str) -> AsrResult {
        AsrResult::from_words(
            text.split_whitespace()
                .map(|word| TimedWord {
                    text: word.to_owned(),
                    start_seconds: 0.4,
                    end_seconds: 0.44,
                    confidence: None,
                })
                .collect(),
            None,
        )
    }

    #[test]
    fn wav_after_an_hour_keeps_the_file_clock() {
        use std::io::{Seek, SeekFrom, Write};
        let scratch = crate::assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
        std::fs::create_dir(&scratch.0).unwrap();
        let path = scratch.0.join("long.wav");
        let start = vis_inference_c::MAX_SAMPLES + RATE as usize;
        let end = start + RATE as usize;
        let bytes = u32::try_from(end * 2).unwrap();
        let mut header = crate::speech::wav(RATE, &[]).unwrap().bytes;
        header[4..8].copy_from_slice(&(bytes + 36).to_le_bytes());
        header[40..44].copy_from_slice(&bytes.to_le_bytes());
        let mut file = std::fs::File::create(&path).unwrap();
        file.write_all(&header).unwrap();
        file.seek(SeekFrom::Start(44 + u64::from(bytes) - 2))
            .unwrap();
        file.write_all(&16384i16.to_le_bytes()).unwrap();
        drop(file);
        let mut wav = vis_inference_c::Wav::open(&path).unwrap();
        assert_eq!(wav.sample_count(), end);
        assert_eq!(wav.read(end - 2..end).unwrap(), [0., 0.5]);
        let row = decode(
            Recording::wav(wav),
            std::slice::from_ref(&(start..end)),
            None,
            context(),
            |part| {
                assert_eq!(part.len(), RATE as usize);
                assert_eq!(part.last(), Some(&0.5));
                Ok(reading("Tak."))
            },
            |_| panic!("unexpected retry"),
            &mut |_| {},
        )
        .unwrap();
        assert_eq!(row.text, "Tak.");
        assert_eq!(row.words[0].start_seconds, 3601.4);
        assert_eq!(row.words[0].end_seconds, 3601.44);
    }

    #[test]
    fn no_retry_on_silence_long_audio_or_success() {
        for (samples, value, reply) in [(16_000, 0., ""), (96_000, 0.1, ""), (16_000, 0.1, "Tak.")]
        {
            let mut calls = 0;
            let row = decode(
                Recording::pcm(&vec![value; samples]),
                std::slice::from_ref(&(0..samples)),
                None,
                context(),
                |_| {
                    calls += 1;
                    Ok(reading(reply))
                },
                |_| panic!("unexpected streaming retry"),
                &mut |_| {},
            )
            .unwrap();
            assert_eq!(calls, 1);
            assert_eq!(row.text, reply);
        }
    }

    #[test]
    fn blank_voiced_window_keeps_stream_words() {
        let pcm = vec![0.1; 4460 * MS];
        let row = decode(
            Recording::pcm(&pcm),
            std::slice::from_ref(&(0..pcm.len())),
            None,
            Final {
                speech: &|_| crate::regions::Regions::from_scores(&[1.; 415]),
                ..context()
            },
            |_| Ok(AsrResult::default()),
            |part| {
                assert_eq!(part.len(), pcm.len());
                Ok(reading("To działa tak wolno."))
            },
            &mut |_| {},
        )
        .unwrap();
        assert_eq!(row.text, "To działa tak wolno.");
    }

    #[test]
    fn retry_short_speech_once_without_moving_the_clock() {
        let pcm = vec![0.1; 2 * RATE as usize];
        let mut lengths = Vec::new();
        let row = decode(
            Recording::pcm(&pcm),
            std::slice::from_ref(&(0..pcm.len())),
            None,
            context(),
            |part| {
                lengths.push(part.len());
                Ok(if lengths.len() == 1 {
                    AsrResult::default()
                } else {
                    reading("Tak.")
                })
            },
            |_| panic!("unexpected streaming retry"),
            &mut |_| {},
        )
        .unwrap();
        assert_eq!(row.text, "Tak.");
        assert_eq!(lengths, [32_000, 41_600]);
        assert!((row.words[0].start_seconds - 0.1).abs() < 1e-9);
    }

    #[test]
    fn retry_blank_split_speech_within_the_window_limit() {
        let mut pcm = vec![0.1; 24 * 16_000];
        pcm[9 * 16_000..11 * 16_000].fill(0.0);
        let mut lengths = Vec::new();
        let row = decode(
            Recording::pcm(&pcm),
            std::slice::from_ref(&(0..pcm.len())),
            None,
            context(),
            |part| {
                lengths.push(part.len());
                Ok(reading(match part.len() {
                    169_600 => "Tak.",
                    224_000 => "Dalej.",
                    _ => "",
                }))
            },
            |_| panic!("unexpected streaming retry"),
            &mut |_| {},
        )
        .unwrap();
        assert_eq!(lengths, [160_000, 169_600, 224_000]);
        assert_eq!(row.text, "Tak. Dalej.");
        assert!((row.words[0].start_seconds - 0.1).abs() < 1e-9);
        assert_eq!(row.words[1].start_seconds, 10.4);
    }

    #[test]
    fn retry_sparse_split_speech_without_losing_the_first_sentence() {
        let mut pcm = vec![0.004; 24 * 16_000];
        pcm[9 * 16_000..11 * 16_000].fill(0.0);
        let mut replies = [
            "First sentence.",
            "First sentence. Here is the rest.",
            "Next speaker.",
        ]
        .into_iter();
        let row = decode(
            Recording::pcm(&pcm),
            std::slice::from_ref(&(0..pcm.len())),
            None,
            Final {
                speech: &|part| {
                    if part.len() == 160_000 {
                        crate::regions::Regions::from_scores(&[1.; 900])
                    } else {
                        Default::default()
                    }
                },
                ..context()
            },
            |_| Ok(reading(replies.next().unwrap())),
            |_| panic!("unexpected streaming retry"),
            &mut |_| {},
        )
        .unwrap();
        assert_eq!(row.text, "First sentence. Here is the rest. Next speaker.");
    }

    #[test]
    fn sparse_retry_keeps_subwindow_offsets() {
        let mut scores = vec![0.; 800];
        scores[10..260].fill(1.);
        scores[410..650].fill(1.);
        let regions = crate::regions::Regions::from_scores(&scores);
        let pcm = vec![0.1; 8 * RATE as usize];
        let cuts = regions.retry_cuts(pcm.len());
        assert_eq!(cuts.len(), 1);
        let mut replies = ["Tak.", "Dalej."].into_iter();
        let result = retry_sparse(&pcm, &regions, &mut |_| {
            Ok(reading(replies.next().unwrap()))
        })
        .unwrap();
        assert_eq!(result.text, "Tak. Dalej.");
        assert_eq!(result.words[1].start_seconds, seconds(cuts[0], RATE) + 0.4);
    }

    #[test]
    fn retry_must_add_speech_not_just_spell_out_digits() {
        assert!(!recovered(
            "Bus 403 travels regularly",
            "Bus four zero free travels regularly now"
        ));
        assert!(recovered(
            "Bus 403 travels regularly",
            "Bus 403 travels regularly to the coast"
        ));
        assert!(!recovered(
            "First speaker",
            "Something else entirely without context"
        ));
    }

    #[test]
    fn boundary_repairs_a_split_word_only_inside_one_speech_window() {
        let pcm = vec![0.1; 30 * 16_000];
        let whole = 0..pcm.len();
        let parts = vis_inference_c::split(&pcm, 20.).unwrap();
        for (windows, active, expected) in [
            (
                std::slice::from_ref(&whole),
                true,
                "Powiedziałem dziś dupa jeszcze raz.",
            ),
            (
                std::slice::from_ref(&whole),
                false,
                "Powiedziałem dziś du pa jeszcze raz.",
            ),
            (
                parts.as_slice(),
                true,
                "Powiedziałem dziś du pa jeszcze raz.",
            ),
        ] {
            let mut replies = [
                "Powiedziałem dziś du",
                "pa jeszcze raz.",
                "Powiedziałem dziś dupa jeszcze raz.",
            ]
            .into_iter();
            let row = decode(
                Recording::pcm(&pcm),
                windows,
                None,
                Final {
                    speech: &|part| {
                        if active && part.len() == 96_000 {
                            crate::regions::Regions::from_scores(&[1.; 598])
                        } else {
                            Default::default()
                        }
                    },
                    ..context()
                },
                |_| Ok(reading(replies.next().unwrap())),
                |_| panic!("unexpected streaming retry"),
                &mut |_| {},
            )
            .unwrap();
            assert_eq!(row.text, expected);
            if active && windows.len() == 1 {
                let cut = seconds(parts[1].start, RATE);
                assert_eq!(row.words[2].text, "dupa");
                assert!((row.words[2].start_seconds - (cut - 3.0 + 0.4)).abs() < 1e-9);
                assert_eq!(row.words[3].start_seconds, cut + 0.4);
            }
            assert_eq!(replies.len(), usize::from(!active || windows.len() > 1));
        }
    }

    #[test]
    fn final_decode_keeps_repeated_words_across_windows() {
        let mut replies = ["Tak.", "Tak, dalej."].into_iter();
        let pcm = vec![0.0; 24 * 16_000];
        let row = decode(
            Recording::pcm(&pcm),
            std::slice::from_ref(&(0..pcm.len())),
            None,
            context(),
            |_| Ok(reading(replies.next().unwrap())),
            |_| panic!("unexpected streaming retry"),
            &mut |_| {},
        )
        .unwrap();
        assert_eq!(row.text, "Tak. Tak, dalej.");
    }

    /// Run with a local speech fixture that previously returned no words.
    #[test]
    fn only_a_confirmed_adjacent_repeat_can_change_a_phrase() {
        let text = "To działa bardzo dobrze";
        let repeat = "To działa bardzo, bardzo dobrze";
        assert!(super::adds_repeat(text, repeat));
        assert!(!super::adds_repeat(
            text,
            "To działa naprawdę bardzo dobrze"
        ));
        assert!(!super::adds_repeat(text, "To działa bardzo bardzo szybko"));
        assert!(!super::adds_repeat(
            repeat,
            "To działa bardzo bardzo bardzo dobrze"
        ));
        let mut results = [repeat, text, text].into_iter();
        assert!(
            super::check_fast_phrase(&vec![0.; 16000], text, &mut |_| {
                Ok(reading(results.next().unwrap()))
            })
            .is_none()
        );
        assert_eq!(results.len(), 0);
        let mut tied = [repeat, text, repeat].into_iter();
        let recovered = super::check_fast_phrase(&vec![0.; 16000], text, &mut |_| {
            Ok(reading(tied.next().unwrap()))
        });
        let recovered = recovered.unwrap();
        assert_eq!(recovered.text, repeat);
        assert!((recovered.words[0].start_seconds - 0.28).abs() < 1e-9);
    }

    #[test]
    fn final_keeps_an_opening_before_a_long_shared_clause() {
        let preview = "W tym razie, więc to nie jest tak, że to zwiększy jakość";
        let text = "Więc to nie jest tak, że to zwiększy jakoś mocno.";
        let full = "W tym raście, więc to nie jest tak, że to zwiększy jakoś mocno.";
        let retry = |candidate: &str| {
            recover_short_final(preview, text, &[0.2; 16000], |_| Some(reading(candidate)))
        };
        assert_eq!(retry(full).as_ref().map(|r| r.text.as_str()), Some(full));
        assert!(
            retry("Inny zupełnie tekst, więc to nie jest tak, że to zwiększy jakoś mocno.")
                .is_none()
        );
        assert!(retry("W tym raście, więc to nie jest tak, że to zwiększy.").is_none());
        assert!(retry(text).is_none());
    }

    #[test]
    fn dictation_uses_short_frames_and_keeps_the_first_words() {
        let (Some(home), Some(dir)) = (
            std::env::var_os("VIS_INFERENCE_TEST_HOME"),
            std::env::var_os("VIS_PREFIX_DIR"),
        ) else {
            return;
        };
        let mut model = Model::open(&Path::new(&home).join("models").join(ASSET)).unwrap();
        let wav = std::fs::read(Path::new(&dir).join("webkitB3.wav")).unwrap();
        let pcm: Vec<_> = wav[44..]
            .as_chunks::<2>()
            .0
            .iter()
            .map(|&pair| f32::from(i16::from_le_bytes(pair)) / 32768.)
            .collect();
        let text = recognize(&model.0, &pcm, ConfidenceMethod::default())
            .unwrap()
            .text;
        assert!(text.to_lowercase().starts_with("w tym raście"), "{text}");
        model.0.set_language(Some("pl")).unwrap();
        let mut reference = model.0.stream(320, threads()).unwrap();
        model.warm_dictation().unwrap();
        let mut live = model.dictation(Some("pl")).unwrap();
        for frame in pcm.chunks(20 * MS) {
            live.feed(frame).unwrap();
            reference.feed(frame).unwrap();
            assert_eq!(live.text(), reference.text());
        }
        live.finish().unwrap();
        reference.finish().unwrap();
        assert_eq!(live.text(), reference.text());
        assert!(!live.text().is_empty());
    }

    #[test]
    fn recover_browser_openings_on_recorded_pcm() {
        let (Some(home), Some(dir)) = (
            std::env::var_os("VIS_INFERENCE_TEST_HOME"),
            std::env::var_os("VIS_PREFIX_DIR"),
        ) else {
            return;
        };
        let worker = crate::speech::Worker::new(Path::new(&home));
        let session = vis_gateway_core::ports::DictationSession {
            id: "prefix".into(),
            title: Some("Panel domowej szklarni w Visie".into()),
        };
        for name in [
            "webkitB3.wav",
            "lost/webkitB23.wav",
            "lost/chromiumB23.wav",
            "before/webkitB3.wav",
            "third/webkitB3.wav",
            "chromiumB3.wav",
        ] {
            let wav = std::fs::read(Path::new(&dir).join(name)).unwrap();
            let samples: Vec<_> = wav[44..]
                .as_chunks::<2>()
                .0
                .iter()
                .map(|&pair| f32::from(i16::from_le_bytes(pair)) / 32768.)
                .collect();
            let decode = |audio: &[f32]| {
                worker
                    .transcribe_pcm(audio, true, Some(&session), &mut |_| {})
                    .unwrap()
            };
            let original = decode(&samples);
            let final_text = recover_short_final(
                "W tym razie, więc to nie jest tak, że to zwiększy jakość",
                &original.text,
                &samples,
                |pcm| Some(decode(pcm)),
            )
            .unwrap_or(original)
            .text;
            assert!(
                final_text.to_lowercase().starts_with("w tym raście, więc")
                    && final_text.ends_with("zwiększy jakoś mocno."),
                "{name}: {final_text}"
            );
        }
    }

    #[test]
    fn short_tail_rechecks_the_fast_phrase_without_replacing_other_words() {
        let mut pcm = vec![0.1; 3000 * MS];
        pcm.extend(vec![0.; 400 * MS]);
        pcm.extend(vec![0.1; 300 * MS]);
        let text = "One two three four five six seven eight nine ten";
        let repeat = "One two three four five five six seven eight nine ten";
        let recover = |candidate: &str| {
            recover_short_final(text, text, &pcm, |part| {
                assert_eq!(part, &pcm[..3140 * MS]);
                Some(reading(candidate))
            })
        };
        assert_eq!(
            recover(repeat).as_ref().map(|r| r.text.as_str()),
            Some(repeat)
        );
        assert!(recover("One two three four five five six").is_none());
    }

    #[test]
    fn short_final_recovers_the_opening_from_a_second_reading() {
        let mut pcm = vec![0.1; 3000 * MS];
        pcm.extend(vec![0.; 400 * MS]);
        pcm.extend(vec![0.1; 300 * MS]);
        let preview = "One two three four five six seven";
        let result = recover_short_final(preview, "One too short", &pcm, |audio| {
            (audio.len() == 3640 * MS).then(|| reading(preview))
        });
        assert_eq!(result.as_ref().map(|r| r.text.as_str()), Some(preview));
    }

    #[test]
    fn recheck_a_short_final_once_on_the_original_samples() {
        let pcm = [0.2; 16000];
        let preview = "Dobro zrobić, co nie, tak";
        let result = super::recover_short_final(preview, "Dobra sobi.", &pcm, |shifted| {
            assert_eq!(shifted.get(8000..), Some(pcm.as_slice()));
            let mut candidate = reading("Dobra zrobić, co nie, tak że da się z.");
            timing::offset(&mut candidate.words, 8000);
            Some(candidate)
        })
        .unwrap();
        assert!((result.words[0].start_seconds - 0.4).abs() < 1e-9);
        assert!(super::recover_short_final(preview, &result.text, &pcm, |_| panic!()).is_none());
        assert!(
            super::recover_short_final("Dobro zrobić, co nie,", "Dobra sobi.", &pcm, |_| Some(
                reading("Dobra sobić, co nie, tak że da się z tym")
            ))
            .is_some()
        );
        assert!(
            super::recover_short_final(preview, "Tak", &pcm, |_| Some(reading(
                "To całkiem inne słowa"
            )))
            .is_none()
        );
    }

    #[test]
    fn short_dictation_needs_a_confident_reading_with_the_same_numbers() {
        let primary = "Змень давка воды на 500 мл.";
        let candidate = "Zmień dawkę wody na 500 ml.";
        assert!(retry_language(primary, "pl"));
        assert!(prefer_reading(primary, candidate, "pl"));
        assert!(!prefer_reading(
            primary,
            &candidate.replace("500", "50"),
            "pl"
        ));
        assert!(!prefer_reading(
            primary,
            "Измени дозу воды на 500 мл.",
            "pl"
        ));
        assert!(!retry_language(primary, "ru"));
        assert!(!retry_language("Wstaw «пример» teraz.", "pl"));
        assert!(!retry_language("Switch to English.", "pl"));
    }

    #[test]
    fn shifted_reading_keeps_quotes_numbers_and_repetitions() {
        let english = "Please check that the microphone is working before we start the meeting.";
        assert!(confirmed_extension("Please check", english, || Some(
            english.into()
        )));
        assert!(prefer_aligned_reading(
            "Dobra sobić, co nie, tak że da się zni.",
            "Dobra zrobić, co nie, także da się z tym",
            true
        ));
        let candidate = "Żeby działać trwał, że to po prostu działa tak wolno.";
        assert!(prefer_aligned_reading(
            "It should be jall fast and lislak, że to po prostu działa tak wolno.",
            candidate,
            false
        ));
        for original in [
            "Test 45, że to po prostu działa tak wolno.",
            "„Fast”, że to po prostu działa tak wolno.",
            "Dużo dużo, że to po prostu działa tak wolno.",
            "Please check that the microphone is working.",
            "Wszystko działa tak wolno.",
        ] {
            assert!(
                !prefer_aligned_reading(original, candidate, false),
                "{original}"
            );
        }
    }

    #[test]
    fn short_polish_opening_and_blank_fallback_keep_the_session_language() {
        let (Some(home), Some(dir)) = (
            std::env::var_os("VIS_INFERENCE_TEST_HOME"),
            std::env::var_os("VIS_INFER_OPENING_DIR"),
        ) else {
            return;
        };
        let worker = crate::speech::Worker::new(Path::new(&home));
        let session = vis_gateway_core::ports::DictationSession {
            id: "opening".into(),
            title: Some("Panel domowej szklarni w Visie".into()),
        };
        let mut errors = Vec::new();
        for name in [
            "webkitAgain",
            "wkSparse",
            "crSparse",
            "webkitWarm",
            "chromiumWarm",
            "webkitA",
            "chromiumA",
            "chromiumFixedA",
            "webkitFixedA",
            "webkitFinal",
            "chromiumFinal",
        ] {
            for n in 0..2 {
                let wav = std::fs::read(Path::new(&dir).join(format!("{name}{n}.wav"))).unwrap();
                let row = worker
                    .transcribe(ENGINE, &wav, true, Some(&session), |_| {})
                    .unwrap();
                let text = &row.text;
                let ok = if n == 0 {
                    text.starts_with("Dobra zrobić")
                        && text.contains("co nie")
                        && text.contains("da się")
                } else {
                    text.starts_with("Żeby")
                        && text.contains("po prostu działa tak wolno")
                        && !text.contains("fast")
                        && !text.contains(" and ")
                };
                if !ok {
                    errors.push(format!("{name}{n}: {text}"));
                }
            }
        }
        assert!(errors.is_empty(), "{errors:#?}");
    }

    #[test]
    fn short_polish_dictation_keeps_the_session_language() {
        let (Some(home), Some(path)) = (
            std::env::var_os("VIS_INFERENCE_TEST_HOME"),
            std::env::var_os("VIS_INFER_PL_WAV"),
        ) else {
            return;
        };
        let worker = crate::speech::Worker::new(Path::new(&home));
        let session = vis_gateway_core::ports::DictationSession {
            id: "greenhouse".into(),
            title: Some("Panel domowej szklarni w Visie".into()),
        };
        let wav = std::fs::read(path).unwrap();
        let row = worker
            .transcribe(ENGINE, &wav, true, Some(&session), |_| {})
            .unwrap();
        assert_eq!(row.text, "Zmień dawkę wody na 500 ml.");
        assert_eq!(row.text, row.segments()[0].text);
        if let Some(ru) = std::env::var_os("VIS_INFER_RU_WAV") {
            let wav = std::fs::read(ru).unwrap();
            let row = worker
                .transcribe(ENGINE, &wav, true, Some(&session), |_| {})
                .unwrap();
            assert_eq!(row.text, "Измени дозу воды на 500 мл.");
        }
    }

    #[test]
    fn fast_repetition_survives_final_decode() {
        let (Some(home), Some(path)) = (
            std::env::var_os("VIS_INFERENCE_TEST_HOME"),
            std::env::var_os("VIS_INFER_REPEAT_WAV"),
        ) else {
            return;
        };
        let worker = crate::speech::Worker::new(Path::new(&home));
        let wav = std::fs::read(path).unwrap();
        let row = worker.transcribe(ENGINE, &wav, true, None, |_| {}).unwrap();
        assert!(row.text.contains("dużo, dużo"), "{row:?}");
    }

    #[test]
    fn voiced_recording_survives_blank_batch() {
        let (Some(home), Some(path)) = (
            std::env::var_os("VIS_INFERENCE_TEST_HOME"),
            std::env::var_os("VIS_INFER_BLANK_WAV"),
        ) else {
            return;
        };
        let worker = crate::speech::Worker::new(Path::new(&home));
        let wav = std::fs::read(path).unwrap();
        let row = worker.transcribe(ENGINE, &wav, true, None, |_| {}).unwrap();
        assert!(!row.text.trim().is_empty());
    }

    /// Set VIS_INFER_GIGAAM to the model directory and VIS_INFER_WAV to a speech clip.
    #[test]
    fn live_final_matches_file_on_the_same_audio() {
        let (Some(dir), Some(wav)) = (
            std::env::var_os("VIS_INFER_GIGAAM"),
            std::env::var_os("VIS_INFER_WAV"),
        ) else {
            return;
        };
        let mut model = Model::open(Path::new(&dir)).unwrap();
        let (rate, source) = crate::speech::mono(&std::fs::read(wav).unwrap()).unwrap();
        // Give both paths the same 16-bit microphone samples at the live wire rate.
        let wire = resample_to(source, rate, LIVE_RATE);
        let wav = crate::speech::wav(LIVE_RATE, &wire).unwrap().bytes;
        let (_, wire) = crate::speech::mono(&wav).unwrap();
        let pcm = resample(wire.clone(), LIVE_RATE);
        let mut stream = model.start(None).unwrap();
        let mut offset = 0;
        for frame in wire.chunks(480) {
            stream.feed(frame, offset).unwrap();
            offset += frame.len();
        }
        let live = stream.finish(context()).unwrap();
        let file = model
            .batch(
                Recording::pcm(&pcm),
                std::slice::from_ref(&(0..pcm.len())),
                context(),
                None,
                &mut |_| {},
            )
            .unwrap();
        assert_eq!(live, file);
    }

    #[test]
    fn whole_audio_matches_streaming_bit_for_bit() {
        let pcm: Vec<f32> = (0..997)
            .map(|i| (f64::from(i) * 0.13).sin() as f32)
            .collect();
        for (rate, target) in [
            (24_000, RATE),
            (44_100, RATE),
            (44_100, 24_000),
            (RATE, 24_000),
        ] {
            for input in [&pcm[..0], &pcm[..1], &pcm[..]] {
                let mut stream = Resampler::new(rate, target);
                let mut chunks = input
                    .chunks(37)
                    .flat_map(|chunk| stream.push(chunk))
                    .collect::<Vec<_>>();
                chunks.extend(stream.flush());
                let whole = resample_whole(input, rate, target);
                assert_eq!(whole.len(), chunks.len());
                assert!(
                    whole
                        .iter()
                        .zip(&chunks)
                        .all(|(a, b)| a.to_bits() == b.to_bits())
                );
            }
        }
    }

    #[test]
    fn listen_back_at_the_recognizer_rate_reuses_the_input() {
        let input = [0.25, -0.5];
        let pcm = resample_borrowed(&input, RATE, RATE);
        assert!(std::ptr::eq(pcm.as_ref(), input.as_slice()));
    }

    #[test]
    fn pieces_resample_like_one_call() {
        let pcm: Vec<f32> = (0..24_000)
            .map(|i| (i as f32 * 0.07).sin() * 0.5 + (i as f32 * 0.31).sin() * 0.2)
            .collect();
        let whole = resample_to(pcm.clone(), 24_000, 16_000);
        assert_eq!(whole.len(), 16_000);
        let mut resampler = Resampler::new(24_000, 16_000);
        let mut pieces = Vec::new();
        for frame in pcm.chunks(480) {
            pieces.extend(resampler.push(frame));
        }
        pieces.extend(resampler.flush());
        assert_eq!(pieces.len(), whole.len());
        let worst = pieces
            .iter()
            .zip(&whole)
            .map(|(a, b)| (a - b).abs())
            .fold(0.0, f32::max);
        assert!(worst < 1e-5, "largest difference {worst}");
    }

    #[test]
    fn the_same_rate_passes_through() {
        let mut resampler = Resampler::new(16_000, 16_000);
        assert_eq!(resampler.push(&[0.25, -0.5]), vec![0.25, -0.5]);
        assert!(resampler.flush().is_empty());
    }
}
