//! Speech recognition with GigaAM Multilingual v2 in the C engine (`vis-inference-c`).
//!
//! One model serves both modes: files decode whole windows split at pauses; live audio decodes in 640 ms chunks
//! for partial text, and the final text of an utterance decodes it again with full context.

mod boundary;
mod choice;
mod gate;
mod recording;
pub(crate) mod threads;
mod timing;
pub(crate) use choice::Score;
pub use recording::Recording;

use std::ops::Range;
use std::sync::{Arc, Mutex, mpsc};
use std::{borrow::Cow, path::Path};
use vis_inference_c::resample::Sinc;
use vis_inference_c::{Reader, Reading};

use crate::{
    AsrResult, ConfidenceMethod, TimedWord, TranscriptMode,
    lexicon::Lexicon,
    live_language::Expected,
    live_text::{LiveText, Spares},
    lock,
};

type DecodeResult = Result<AsrResult, vis_inference_c::Error>;

pub(crate) const ENGINE: &str = "gigaam-local";
pub(crate) const ASSET: &str = "gigaam-multilingual-v2-q8";
pub(crate) const FILE: &str = "gigaam-multilingual-v2.q8.tstt";
/// The weights again, packed for the matrix unit of the CPU. Vis makes this file, and can make it again.
pub(crate) const PANELS: &str = "gigaam-panels.bin";
pub(crate) const RATE: u32 = vis_inference_c::SAMPLE_RATE;
/// Live audio arrives at the voice wire rate (`contract/schema/voice.json`).
pub(crate) const LIVE_RATE: u32 = 24_000;
pub(crate) const LIVE_CHUNK_MS: u32 = 640;
/// Offline retries use the wider context and alignment they were tuned for.
const RETRY_CHUNK_MS: u32 = 640;
const RETRY_CHUNK: usize = RETRY_CHUNK_MS as usize;
/// Longest window of one full-context decode; attention cost grows with its square.
const WINDOW_S: u16 = 20;
const MARGIN: usize = 300 * MS;
const MS: usize = vis_inference_c::VAD_HOP / 10;
/// Samples of one second.
pub(crate) const SECOND: usize = 1000 * MS;
/// Samples of one live chunk.
pub(crate) const LIVE_CHUNK: usize = LIVE_CHUNK_MS as usize * MS;
const _: () = assert!(SECOND == RATE as usize);

fn window_samples() -> usize {
    usize::from(WINDOW_S).saturating_mul(1000 * MS)
}

fn ms(count: usize) -> usize {
    count.saturating_mul(MS)
}

/// `part` after `lead` samples of silence.
fn padded(lead: usize, part: &[f32]) -> Vec<f32> {
    let mut audio = vec![0.; lead];
    audio.extend_from_slice(part);
    audio
}

pub(crate) struct Model {
    weights: vis_inference_c::Model,
    gate: gate::Gate,
    /// Reads the words of a speaker.
    speaker: Mutex<Reader>,
    /// Idle readers of files. A turn at the gate lends one, so many files do not need more of them than one file.
    files: Mutex<Vec<Reader>>,
    spares: Arc<Spares>,
}

#[derive(Clone, Copy)]
pub(crate) enum Language<'a> {
    /// Read in the languages that the speaker probably uses. Another one can still win.
    Expected(&'a Expected),
    /// Use the caller's language for every window and retry.
    Selected(&'a str),
}

/// The languages for the parts of one recording.
#[derive(Clone, Copy)]
struct Spoken<'a> {
    selected: Option<&'a str>,
    expected: Option<&'a Expected>,
    /// The speaker uses languages with Latin letters.
    latin: Option<&'a Expected>,
}

#[derive(Clone, Copy)]
pub(crate) struct Final<'a> {
    pub(crate) mode: TranscriptMode,
    pub(crate) confidence_method: ConfidenceMethod,
    pub(crate) lexicon: &'a Lexicon,
    /// The text prefers software words over others that sound the same.
    pub(crate) software: bool,
    pub(crate) speech: &'a (dyn Fn(&[f32]) -> crate::regions::Regions + Sync),
}

pub(crate) struct Stream {
    inner: LiveText,
    /// The utterance at `RATE`, kept for the final reading.
    pcm: Vec<f32>,
    resampler: Resampler,
    received: usize,
    text: String,
    revision: u32,
}

impl Model {
    pub(crate) fn open(dir: &Path) -> Result<Self, String> {
        let weights = vis_inference_c::Model::open_with(&dir.join(FILE), Some(&dir.join(PANELS)))
            .map_err(|err| err.to_string())?;
        let speaker = weights
            .reader(threads::full())
            .map_err(|err| err.to_string())?;
        Ok(Self {
            weights,
            gate: gate::Gate::new(threads::windows(usize::MAX).0),
            speaker: Mutex::new(speaker),
            files: Mutex::default(),
            spares: Arc::default(),
        })
    }

    /// The same weights, for work without the lock of the decoder.
    pub(crate) fn weights(&self) -> vis_inference_c::Model {
        self.weights.clone()
    }

    /// Touch the mapped weights on a disposable stream. The last mel frame
    /// spans 20 ms at a 10 ms hop, so one window needs 10 ms extra.
    pub(crate) fn warm_dictation(&self) -> Result<(), String> {
        let mut stream = self
            .weights
            .stream(LIVE_CHUNK_MS, threads::live())
            .map_err(|err| err.to_string())?;
        stream
            .feed(&[0.0; LIVE_CHUNK + 10 * MS])
            .map_err(|err| err.to_string())?;
        Ok(())
    }

    pub(crate) fn dictation(&self, hint: Option<&str>) -> Result<LiveText, String> {
        LiveText::new(&self.weights, hint, threads::live(), &self.spares)
            .map_err(|err| err.to_string())
    }

    /// Opens a live stream. `language` is a code the model knows; `None` detects it.
    pub(crate) fn start(&self, language: Option<&str>) -> Result<Stream, String> {
        Ok(Stream {
            inner: LiveText::new(&self.weights, language, threads::live(), &self.spares)
                .map_err(|err| err.to_string())?,
            text: String::new(),
            pcm: Vec::new(),
            resampler: Resampler::new(LIVE_RATE, RATE),
            received: 0,
            revision: 0,
        })
    }

    /// Read the synthetic audio without applying learned corrections. `None` when someone else reads.
    pub(crate) fn raw(&self, pcm: &[f32]) -> Option<String> {
        let _turn = self.gate.try_take()?;
        let (reading, _) = lock(&self.speaker).read(None, pcm, false).ok()?;
        Some(reading.text)
    }

    pub(crate) fn batch(
        &self,
        mut pcm: Recording<'_>,
        windows: &[Range<usize>],
        context: Final<'_>,
        language: Option<Language<'_>>,
        report: &mut impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let (selected, expected) = match language {
            Some(Language::Selected(code)) => (Some(code), None),
            Some(Language::Expected(expected)) => (None, Some(expected)),
            None => (None, None),
        };
        // A recording with several windows can have other speakers. It must not mix two alphabets.
        let latin = expected.filter(|expected| expected.is_latin && windows.len() == 1);
        let spoken = Spoken {
            selected,
            expected,
            latin,
        };
        let work = gate::Work::of(pcm.len());
        let parts = parts(&mut pcm, windows)?;
        let (lanes, threads) = match work {
            gate::Work::Speaker => (1, threads::full()),
            gate::Work::File => threads::windows(parts.len()),
        };
        let lane = |_| self.lane(work, threads, spoken, context);
        let lanes = (0..lanes).map(lane).collect();
        let row = decode(pcm, &parts, selected, context, lanes, report);
        // Another file that is read now opens new ones.
        lock(&self.files).clear();
        row
    }

    /// Reads with the reader that belongs to a turn.
    fn read_with<T>(
        &self,
        work: gate::Work,
        threads: usize,
        read: impl FnOnce(&mut Reader) -> Result<T, vis_inference_c::Error>,
    ) -> Result<T, vis_inference_c::Error> {
        let _turn = self.gate.take(work);
        if work == gate::Work::Speaker {
            return read(&mut lock(&self.speaker));
        }
        let idle = lock(&self.files).pop();
        let mut reader = idle.map_or_else(|| self.weights.reader(threads), Ok)?;
        reader.set_threads(threads);
        let result = read(&mut reader);
        lock(&self.files).push(reader);
        result
    }

    fn lane<'a>(
        &'a self,
        work: gate::Work,
        threads: usize,
        spoken: Spoken<'a>,
        context: Final<'a>,
    ) -> Lane<impl FnMut(&[f32]) -> DecodeResult + 'a, impl FnMut(&[f32]) -> DecodeResult + 'a>
    {
        let read = move |code: Option<&str>, part: &[f32]| {
            self.read_with(work, threads, |reader| {
                recognize(reader, code, part, context, spoken.latin)
            })
        };
        let transcribe = move |part: &[f32]| {
            let Some(expected) = spoken.expected else {
                return read(spoken.selected, part);
            };
            let has_voice = || (context.speech)(part).voiced > 0;
            choice::surest(expected, has_voice, |code| read(code, part))
        };
        let stream = move |part: &[f32]| {
            let first = spoken.expected.map(|expected| expected.first.as_str());
            let code = first.or(spoken.selected);
            stream_reading(&self.weights, code, part, context.confidence_method)
        };
        Lane { transcribe, stream }
    }
}

fn onset_ms(part: &[f32]) -> usize {
    part.iter()
        .position(|v| v.abs() >= 0.025)
        .unwrap_or(part.len())
        / MS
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

/// The word is `latin` in Polish letters.
fn same_sound(word: &str, mut latin: &str) -> bool {
    for c in word.chars() {
        let Some(rest) = choice::polish_letters(c).and_then(|sound| latin.strip_prefix(sound))
        else {
            return false;
        };
        latin = rest;
    }
    latin.is_empty()
}

fn recognize(
    reader: &mut Reader,
    language: Option<&str>,
    pcm: &[f32],
    context: Final<'_>,
    latin: Option<&Expected>,
) -> DecodeResult {
    let (primary, alternative) = reader.read(language, pcm, context.software)?;
    let wrong_script = |reading: &Reading| latin.is_some() && choice::is_wrong_script(reading);
    let reading = if polish_reading(&primary.text, &alternative.text)
        || (wrong_script(&primary) && !alternative.text.is_empty())
    {
        alternative
    } else {
        primary
    };
    let mut result = timing::from_tokens(
        &reading.text,
        &reading.tokens,
        pcm.len(),
        context.confidence_method,
    )?;
    result.score = Score::of_reading(&reading);
    if wrong_script(&reading) {
        // Any other reading is better.
        result.score = Score::default();
        if latin.is_some_and(|expected| expected.first == "pl") {
            choice::write_in_polish(&mut result);
        }
    }
    Ok(result)
}

/// A reading of `lead` and `pcm` together fits one window.
pub(crate) fn has_room_for_lead(lead: &[f32], pcm: &[f32]) -> bool {
    !lead.is_empty() && lead.len().saturating_add(pcm.len()) <= window_samples()
}

/// Leaves out the words that start in `lead`, and moves the rest onto the clock of `pcm`.
pub(crate) fn without_lead(mut reading: AsrResult, lead: &[f32], pcm: &[f32]) -> AsrResult {
    let start = seconds(lead.len(), RATE);
    reading.words.retain(|word| word.start_seconds >= start);
    let mut reading = timing::unpad(reading, lead.len(), pcm.len());
    // The final before this one ends as a sentence, so this one starts as a sentence.
    if let Some(word) = reading.words.first_mut() {
        word.text = recase(&word.text, |c| c.to_uppercase().collect());
    }
    reading.text = crate::transcript::text(&reading.words);
    let start = u64::try_from(lead.len() / MS).unwrap_or(u64::MAX);
    if let Some(spans) = &mut reading.speech_spans_ms {
        spans.retain(|span| span.end > start);
        for span in spans {
            *span = span.start.saturating_sub(start)..span.end.saturating_sub(start);
        }
    }
    reading
}

/// The model can drop speech after a pause. `text` must have most of the words that the speaker saw, or most of their
/// letters: "commit" stands for "co mi t", and "25" for two words.
pub(crate) fn covers(text: &str, live: &str) -> bool {
    let most = |found: usize, seen: usize| found.saturating_mul(5) >= seen.saturating_mul(4);
    let letters = |text: &str| words(text).map(|word| word.chars().count()).sum();
    let seen = words(live).count();
    seen > 0 && (most(words(text).count(), seen) || most(letters(text), letters(live)))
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
    let frame = 20 * MS; // 320 samples
    let energy = |part: &[f32]| part.iter().map(|x| x * x).sum::<f32>();
    let quiet = energy(pcm) * 0.01 / (pcm.len() as f32 / 320.);
    let mut run = 0_u32;
    for (i, part) in pcm.chunks_exact(frame).enumerate() {
        run = if energy(part) <= quiet {
            run.saturating_add(1)
        } else {
            0
        };
        if run == 15 && i >= 107 {
            let tail = pcm
                .chunks_exact(frame)
                .skip(i.saturating_add(1))
                .filter(|chunk| energy(chunk) > quiet)
                .take(50)
                .count();
            if (1..50).contains(&tail) {
                return pcm.get(..i.saturating_sub(7).saturating_mul(frame));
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
        let margin = ms((RETRY_CHUNK + 416).saturating_sub(onset_ms(pcm) % RETRY_CHUNK));
        let alternative = timing::unpad(retry(&padded(margin, pcm))?, margin, pcm.len());
        let candidate = tokens(&alternative.text);
        let (gained, rest) = candidate.split_at_checked(missing)?;
        return (rest == complete
            && gained.iter().zip(&live).filter(|(a, b)| a == b).count() >= 2
            && numbers(gained).eq(numbers(live.get(..missing)?)))
        .then_some(alternative);
    }
    // A truncated final needs independent support from the preview.
    let truncated = seen >= count.saturating_add(2)
        && seen.saturating_mul(2) >= count.saturating_mul(3)
        && !covers(text, preview);
    if let Some(prefix) = before_short_tail(pcm) {
        // Never substitute a prefix for the full reading. The only allowed
        // change here is a single adjacent repetition of an existing word.
        if ms(count.saturating_mul(350)) >= prefix.len()
            && !adds_repeat(preview, text)
            && let Some(candidate) = retry(prefix)
            && adds_repeat(text, &candidate.text)
        {
            return Some(candidate);
        }
        if truncated
            && let Some(candidate) = retry(&padded(500 * MS, prefix))
            && restores(&tokens(&candidate.text), &complete, &live)
        {
            return Some(timing::unpad(candidate, 500 * MS, prefix.len()));
        }
    }
    if !truncated {
        return None;
    }
    let alternative = timing::unpad(retry(&padded(500 * MS, pcm))?, 500 * MS, pcm.len());
    let candidate: std::collections::HashSet<_> =
        words(&alternative.text).map(str::to_lowercase).collect();
    let shared: std::collections::HashSet<_> = words(preview)
        .map(str::to_lowercase)
        .filter(|w| candidate.contains(w))
        .collect();
    (words(&alternative.text).count() >= count.saturating_add(2) && shared.len() >= 2)
        .then_some(alternative)
}

/// How many words of `live` come before and after `text`. Two words at an edge of `text` name its place in `live`.
/// Without them the readings differ in more than their edges, and nothing is known to be lost.
fn lost_edges(live: &[String], text: &[String]) -> (usize, usize) {
    let size = text.len().min(2);
    let (Some(first), Some(last)) = (text.get(..size), text.len().checked_sub(size)) else {
        return (0, 0);
    };
    if size == 0 {
        return (0, 0);
    }
    let last = text.get(last..).unwrap_or_default();
    let head = live.windows(size).position(|run| run == first);
    let tail = live.windows(size).rev().position(|run| run == last);
    // The model writes a repeated word once.
    let head = head.filter(|&head| live.get(head.wrapping_sub(1)) != text.first());
    let tail = tail.filter(|&tail| live.get(live.len().saturating_sub(tail)) != text.last());
    (head.unwrap_or(0), tail.unwrap_or(0))
}

/// The key of each word, as `lost_edges` compares them.
fn word_keys(line: &[TimedWord]) -> Vec<String> {
    let key = |word: &TimedWord| words(&word.text).collect::<String>().to_lowercase();
    line.iter().map(key).collect()
}

/// `live` with the spelling of a final, and without its fillers.
fn seen_words(live: &str, text: &str, lexicon: &Lexicon) -> Vec<TimedWord> {
    let line = live
        .split_whitespace()
        .filter(|word| words(word).next().is_some())
        .map(|word| TimedWord {
            text: word.to_owned(),
            start_seconds: 0.,
            end_seconds: 0.,
            confidence: None,
        })
        .collect();
    let language = crate::live_language::detect(text);
    AsrResult::from_windows([line], TranscriptMode::Clean, language.as_deref(), lexicon).words
}

/// The speaker saw words before or after all words of `text`.
pub(crate) fn loses_edge(live: &str, reading: &AsrResult, lexicon: &Lexicon) -> bool {
    let live = word_keys(&seen_words(live, &reading.text, lexicon));
    lost_edges(&live, &word_keys(&reading.words)) != (0, 0)
}

/// Puts back the first and last words that the speaker saw and `reading` dropped.
pub(crate) fn keep_seen(live: &str, mut reading: AsrResult, lexicon: &Lexicon) -> AsrResult {
    let mut head = seen_words(live, &reading.text, lexicon);
    let (before, after) = lost_edges(&word_keys(&head), &word_keys(&reading.words));
    if (before, after) == (0, 0) {
        return reading;
    }
    let mut tail = head.split_off(head.len().saturating_sub(after));
    let next = head.get(before).map(|word| word.text.clone());
    head.truncate(before);
    let is_lower = |word: &str| word.chars().next().is_some_and(char::is_lowercase);
    if before > 0
        && let Some(first) = reading.words.first_mut()
    {
        for word in &mut head {
            word.start_seconds = first.start_seconds;
            word.end_seconds = first.start_seconds;
        }
        // It no longer starts the sentence.
        if next.as_deref().is_some_and(is_lower) {
            first.text = recase(&first.text, |c| c.to_lowercase().collect());
        }
    }
    if let (Some(last), Some(end)) = (reading.words.last_mut(), tail.last_mut()) {
        // The end of the sentence moves to the new last word.
        let kept = last.text.trim_end_matches(['.', '!', '?', '…']).len();
        end.text.push_str(&last.text.split_off(kept));
        let at = last.end_seconds;
        for word in &mut tail {
            word.start_seconds = at;
            word.end_seconds = at;
        }
    }
    head.append(&mut reading.words);
    head.append(&mut tail);
    if let Some(first) = head.first_mut().filter(|_| before > 0) {
        first.text = recase(&first.text, |c| c.to_uppercase().collect());
    }
    reading.text = crate::transcript::text(&head);
    reading.words = head;
    reading
}

/// `word` with another first letter.
fn recase(word: &str, change: impl Fn(char) -> String) -> String {
    let mut chars = word.chars();
    let first = chars.next().map(change).unwrap_or_default();
    first + chars.as_str()
}

fn numbers(words: &[String]) -> impl Iterator<Item = &String> {
    words.iter().filter(|w| w.contains(char::is_numeric))
}

/// The preview supports the longer reading, and no number changes.
fn restores(restored: &[String], complete: &[String], live: &[String]) -> bool {
    let shared = live.iter().filter(|w| restored.contains(w)).count();
    restored.len() >= live.len()
        && live.get(..2).is_some_and(|w| restored.starts_with(w))
        && numbers(complete).eq(numbers(restored))
        && shared.saturating_mul(3) >= live.len().saturating_mul(2)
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
        let room = window_samples().saturating_sub(part.len()).min(100 * MS);
        return transcribe(&padded(room, &audio)).map(|r| timing::unpad(r, room, part.len()));
    }
    let mut start = 0;
    let mut readings = Vec::new();
    let mut score = Score::default();
    for end in cuts.into_iter().chain([part.len()]) {
        let span = audio
            .get(start..end)
            .ok_or(vis_inference_c::Error::Audio("invalid retry window"))?;
        let mut reading = transcribe(span)?;
        timing::offset(&mut reading.words, start);
        readings.extend(reading.words);
        score.add(reading.score);
        start = end;
    }
    Ok(AsrResult {
        score,
        ..AsrResult::from_words(readings, None)
    })
}

// Full-context recognition can return only blanks even with several seconds
// of clear speech. The streaming decoder uses a different attention window.
fn stream_reading(
    model: &vis_inference_c::Model,
    language: Option<&str>,
    part: &[f32],
    method: ConfidenceMethod,
) -> DecodeResult {
    let mut stream = model.stream_in(language, RETRY_CHUNK_MS, threads::live())?;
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
    after.len() == before.len().saturating_add(1)
        && after
            .array_windows()
            .enumerate()
            .any(|(i, [word, repeat])| {
                let next = i.saturating_add(1);
                word == repeat
                    && word.chars().count() >= 3
                    && word.chars().all(char::is_alphabetic)
                    && before.get(i.wrapping_sub(1)) != Some(word)
                    && before.get(next) != Some(word)
                    && before
                        .iter()
                        .eq(after.iter().take(i).chain(after.iter().skip(next)))
            })
}

fn check_fast_phrase(
    part: &[f32],
    text: &str,
    transcribe: &mut impl FnMut(&[f32]) -> DecodeResult,
) -> Option<AsrResult> {
    // Bound the extra work to short, fast finals. Never delay a stream update.
    if !(1000 * MS..=6000 * MS).contains(&part.len())
        || ms(words(text).count().saturating_mul(350)) < part.len()
    {
        return None;
    }
    let candidate = transcribe(&padded(120 * MS, part)).ok()?;
    if !adds_repeat(text, &candidate.text) {
        return None;
    }
    let confirmation = transcribe(&padded(MARGIN, part)).ok()?;
    if words(&candidate.text).eq(words(&confirmation.text)) {
        return Some(timing::unpad(candidate, 120 * MS, part.len()));
    }
    // Only break a tie if the second pass agreed with the original reading.
    if !words(text).eq(words(&confirmation.text)) {
        return None;
    }
    let tie_break = transcribe(&padded(240 * MS, part)).ok()?;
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
    let mut reading = transcribe(part).map_err(|err| err.to_string())?;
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
            reading = timing::unpad(
                transcribe(&padded).map_err(|err| err.to_string())?,
                MARGIN,
                part.len(),
            );
        }
        if split
            && sparse(regions.voiced, &reading.text)
            && let Ok(candidate) = retry_sparse(part, &regions, transcribe)
            && recovered(&reading.text, &candidate.text)
        {
            reading = candidate;
        }
        if reading.text.trim().is_empty() && regions.voiced >= 500 * MS {
            reading = stream(part).map_err(|err| err.to_string())?;
        }
    } else if let Some(candidate) = check_fast_phrase(part, &reading.text, transcribe) {
        reading = candidate;
    }
    Ok(reading)
}

/// At most `WINDOW_S` seconds of a recording.
struct Part {
    span: Range<usize>,
    /// Its window has more parts.
    split: bool,
    /// The window, when this part does not start it. The cut before the part can be inside speech.
    window: Option<Range<usize>>,
}

/// Splits whole windows at pauses.
fn parts(pcm: &mut Recording<'_>, windows: &[Range<usize>]) -> Result<Vec<Part>, String> {
    let mut parts = Vec::new();
    for window in windows {
        let spans = pcm.split(window.clone())?;
        let split = spans.len() > 1;
        for span in spans {
            let window = (span.start != window.start).then(|| window.clone());
            parts.push(Part {
                span,
                split,
                window,
            });
        }
    }
    Ok(parts)
}

/// The two ways to read a part. The lanes of a long recording work beside each other.
struct Lane<T, S> {
    transcribe: T,
    stream: S,
}

struct Heard {
    reading: AsrResult,
    /// The words around the cut before the part.
    bridge: Vec<TimedWord>,
}

/// The place of a part in the recording, and what a lane made of it.
type Row = (usize, Result<Heard, String>);

struct Queue<'a> {
    parts: &'a [Part],
    /// The first part that no lane has taken.
    next: usize,
    pcm: Recording<'a>,
}

impl<'a> Queue<'a> {
    fn take(&mut self) -> Option<(usize, &'a Part)> {
        let index = self.next;
        let part = self.parts.get(index)?;
        self.next = index.saturating_add(1);
        Some((index, part))
    }
}

impl<T, S> Lane<T, S>
where
    T: FnMut(&[f32]) -> DecodeResult,
    S: FnMut(&[f32]) -> DecodeResult,
{
    /// Takes one part after another. A failure stops all lanes.
    fn run(mut self, queue: &Mutex<Queue<'_>>, context: Final<'_>, mut done: impl FnMut(Row)) {
        loop {
            let Some((index, part)) = lock(queue).take() else {
                return;
            };
            let heard = self.hear(part, queue, context);
            if heard.is_err() {
                lock(queue).parts = &[];
            }
            done((index, heard));
        }
    }

    fn hear(
        &mut self,
        part: &Part,
        queue: &Mutex<Queue<'_>>,
        context: Final<'_>,
    ) -> Result<Heard, String> {
        let read = |range| lock(queue).pcm.read(range).map(<[f32]>::to_vec);
        let Self { transcribe, stream } = self;
        let audio = read(part.span.clone())?;
        let reading = decode_part(&audio, part.split, context, transcribe, stream)?;
        let bridge = match &part.window {
            Some(window) if reading.words.len() >= 2 => {
                let cut = part.span.start;
                let start = cut.saturating_sub(3000 * MS).max(window.start);
                let end = cut.saturating_add(3000 * MS).min(window.end);
                boundary::bridge(&read(start..end)?, start, cut, context, transcribe)
            }
            _ => Vec::new(),
        };
        Ok(Heard { reading, bridge })
    }
}

/// Runs the lanes until the queue is empty. This thread is a lane too. `keep` gets the parts in any order.
fn run_all<T, S>(
    mut lanes: Vec<Lane<T, S>>,
    queue: &Mutex<Queue<'_>>,
    context: Final<'_>,
    mut keep: impl FnMut(Row),
) where
    T: FnMut(&[f32]) -> DecodeResult + Send,
    S: FnMut(&[f32]) -> DecodeResult + Send,
{
    let here = lanes.pop();
    let (send, others) = mpsc::channel();
    std::thread::scope(|scope| {
        for lane in lanes {
            let send = send.clone();
            // The receiver stays until all lanes end.
            let run = move || lane.run(queue, context, |row| drop(send.send(row)));
            // When the system has no thread for it, the other lanes read its parts.
            drop(std::thread::Builder::new().spawn_scoped(scope, run));
        }
        drop(send);
        if let Some(lane) = here {
            lane.run(queue, context, |row| {
                std::iter::once(row)
                    .chain(others.try_iter())
                    .for_each(&mut keep);
            });
        }
        others.into_iter().for_each(keep);
    });
}

/// Decodes the parts of a recording, reporting percent done.
fn decode<T, S>(
    pcm: Recording<'_>,
    parts: &[Part],
    language: Option<&str>,
    context: Final<'_>,
    lanes: Vec<Lane<T, S>>,
    report: &mut impl FnMut(u32),
) -> Result<AsrResult, String>
where
    T: FnMut(&[f32]) -> DecodeResult + Send,
    S: FnMut(&[f32]) -> DecodeResult + Send,
{
    let queue = Mutex::new(Queue {
        parts,
        next: 0,
        pcm,
    });
    let mut heard: Vec<_> = parts.iter().map(|_| None).collect();
    let mut count = 0_usize;
    run_all(lanes, &queue, context, |(index, part)| {
        let is_read = part.is_ok();
        if let Some(place) = heard.get_mut(index) {
            *place = Some(part);
        }
        if !is_read {
            return;
        }
        count = count.saturating_add(1);
        let percent = count.saturating_mul(100).checked_div(parts.len());
        let percent = percent.and_then(|n| u32::try_from(n).ok());
        report(percent.unwrap_or(99).min(99));
    });
    let mut chunks: Vec<Vec<TimedWord>> = Vec::with_capacity(parts.len());
    let mut score = Score::default();
    for (part, heard) in parts.iter().zip(heard) {
        // The lanes take the parts in order, so a failure comes before the parts that nobody read.
        let Heard { reading, bridge } = heard.ok_or("The ASR worker failed")??;
        score.add(reading.score);
        let mut words = reading.words;
        timing::offset(&mut words, part.span.start);
        if let Some(left) = chunks.last_mut() {
            boundary::repair(bridge, left, &mut words);
        }
        chunks.push(words);
    }
    Ok(AsrResult {
        score,
        ..AsrResult::from_windows(chunks, context.mode, language, context.lexicon)
    })
}

impl Stream {
    /// Feeds live audio at `LIVE_RATE`; returns the whole text and its revision when the text changes.
    pub(crate) fn feed(
        &mut self,
        samples: &[f32],
        offset: usize,
    ) -> Result<Option<(String, u32)>, String> {
        if offset != self.received || !samples.iter().all(|n| n.is_finite()) {
            return Err("Invalid speech offset or samples".into());
        }
        let pcm = self.resampler.push(samples);
        let text = self.inner.feed(&pcm).map_err(|err| err.to_string())?;
        let changed = text != self.text;
        if changed {
            text.clone_into(&mut self.text);
        }
        self.pcm.extend_from_slice(&pcm);
        self.received = self.received.saturating_add(samples.len());
        if !changed {
            return Ok(None);
        }
        self.revision = self.revision.saturating_add(1);
        Ok(Some((self.text.clone(), self.revision)))
    }

    /// The whole utterance at `RATE` and the last live text.
    pub(crate) fn finish(mut self) -> (Vec<f32>, String) {
        self.pcm.extend(self.resampler.flush());
        (self.pcm, self.text)
    }
}

/// Sample count as seconds; a live stream stays far below `u32::MAX` samples.
pub(crate) fn seconds(samples: usize, rate: u32) -> f64 {
    f64::from(u32::try_from(samples).unwrap_or(u32::MAX)) / f64::from(rate)
}

/// A sample index as a position in the audio.
fn real(index: usize) -> f64 {
    index as f64
}

/// The last sample index at or before `position`. A negative position gives 0.
fn whole(position: f64) -> usize {
    position as usize
}

/// Windowed-sinc resampler for audio that arrives in pieces. It keeps the input it still needs, so piece
/// edges give the same output as one whole call.
pub(crate) struct Resampler {
    sinc: Sinc,
    /// Input samples from absolute index `base`.
    buf: Vec<f32>,
    base: usize,
    /// Index of the next output sample.
    produced: usize,
}

impl Resampler {
    pub(crate) fn new(from: u32, to: u32) -> Self {
        Self {
            sinc: Sinc::new(from, to),
            buf: Vec::new(),
            base: 0,
            produced: 0,
        }
    }

    fn end(&self, input: &[f32]) -> f64 {
        real(self.base + input.len())
    }

    fn samples(&self, input: &[f32], limit: f64) -> Vec<f32> {
        self.sinc.run(input, self.base, self.produced, limit)
    }

    fn drain(&mut self, limit: f64) -> Vec<f32> {
        let out = self.samples(&self.buf, limit);
        self.produced += out.len();
        let next = real(self.produced) / self.sinc.ratio();
        let keep = whole(next - self.sinc.width()).max(self.base);
        self.buf.drain(..(keep - self.base).min(self.buf.len()));
        self.base = keep;
        out
    }

    /// Adds input and returns every output sample whose window is complete.
    pub(crate) fn push(&mut self, input: &[f32]) -> Vec<f32> {
        if self.sinc.ratio() == 1.0 {
            return input.to_vec();
        }
        self.buf.extend_from_slice(input);
        self.drain(self.end(&self.buf) - self.sinc.width())
    }

    /// Returns the remaining output; the missing input after the end counts as silence.
    pub(crate) fn flush(&mut self) -> Vec<f32> {
        if self.sinc.ratio() == 1.0 {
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

    /// Reads with one lane.
    fn decode(
        mut pcm: Recording<'_>,
        windows: &[Range<usize>],
        language: Option<&str>,
        context: Final<'_>,
        transcribe: impl FnMut(&[f32]) -> DecodeResult + Send,
        stream: impl FnMut(&[f32]) -> DecodeResult + Send,
        report: &mut impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let parts = parts(&mut pcm, windows)?;
        let lanes = vec![Lane { transcribe, stream }];
        super::decode(pcm, &parts, language, context, lanes, report)
    }

    /// Windows of 1 to 6 seconds. Each has its own loudness, which names it.
    fn numbered() -> (Vec<f32>, Vec<Range<usize>>) {
        let mut pcm = Vec::new();
        let mut windows = Vec::new();
        for i in 0..24 {
            let start = pcm.len();
            pcm.resize(start + (1 + i % 6) * SECOND, real(i + 1) as f32 / 100.);
            windows.push(start..pcm.len());
        }
        (pcm, windows)
    }

    type Read = fn(&[f32]) -> DecodeResult;

    fn lanes<'a>(
        count: usize,
        read: impl Fn(&[f32]) -> DecodeResult + Copy + Send + 'a,
    ) -> Vec<Lane<impl FnMut(&[f32]) -> DecodeResult + 'a, Read>> {
        let lane = |_| Lane {
            transcribe: read,
            stream: (|_| panic!("unexpected streaming retry")) as Read,
        };
        (0..count).map(lane).collect()
    }

    #[test]
    fn lanes_beside_each_other_give_the_text_of_one() {
        let (pcm, windows) = numbered();
        let together = std::sync::Barrier::new(3);
        let run = |count| {
            let read = |part: &[f32]| {
                if count > 1 && part[0] < 0.035 {
                    // Each of the first three windows waits for the other two.
                    together.wait();
                }
                Ok(reading(&format!("Okno {}.", (part[0] * 100.).round())))
            };
            let mut pcm = Recording::pcm(&pcm);
            let parts = parts(&mut pcm, &windows).unwrap();
            let mut seen = Vec::new();
            let row = super::decode(pcm, &parts, None, context(), lanes(count, read), &mut |n| {
                seen.push(n);
            });
            assert_eq!(seen.len(), windows.len());
            assert!(seen.is_sorted() && seen.last() == Some(&99), "{seen:?}");
            row.unwrap()
        };
        let (one, three) = (run(1), run(3));
        assert!(one.text.starts_with("Okno 1. Okno 2."), "{}", one.text);
        assert_eq!(one.text, three.text);
        let times = |row: &AsrResult| -> Vec<f64> {
            row.words.iter().map(|word| word.start_seconds).collect()
        };
        assert_eq!(times(&one), times(&three));
    }

    /// Run with a local model and recording.
    #[test]
    fn a_real_file_reads_the_same_with_any_number_of_lanes() {
        let (Some(dir), Some(wav)) = (
            crate::env_path("VIS_INFER_GIGAAM"),
            crate::env_path("VIS_INFER_WAV"),
        ) else {
            return;
        };
        let model = Model::open(&dir).unwrap();
        let mut pcm = vis_inference_c::read_wav(&wav).unwrap();
        while pcm.len() < 60 * SECOND {
            pcm.extend_from_within(..);
        }
        let whole = 0..pcm.len();
        let whole = std::slice::from_ref(&whole);
        let spoken = Spoken {
            selected: None,
            expected: None,
            latin: None,
        };
        let read = |count| {
            let mut pcm = Recording::pcm(&pcm);
            let parts = parts(&mut pcm, whole).unwrap();
            let lane = |_| model.lane(gate::Work::File, 2, spoken, context());
            let lanes = (0..count).map(lane).collect();
            super::decode(pcm, &parts, None, context(), lanes, &mut |_| {}).unwrap()
        };
        let one = read(1);
        assert_eq!(lock(&model.files).len(), 1);
        assert!(one.words.len() > 20, "{}", one.text);
        // More lanes than windows that the gate lets through: no reader is made for the rest.
        assert_eq!(format!("{:?}", read(5)), format!("{one:?}"));
        assert!(lock(&model.files).len() <= threads::windows(usize::MAX).0);
        let batch = model.batch(Recording::pcm(&pcm), whole, context(), None, &mut |_| {});
        assert_eq!(format!("{:?}", batch.unwrap()), format!("{one:?}"));
        assert!(lock(&model.files).is_empty());
    }

    #[test]
    fn a_failed_window_stops_all_lanes_and_the_first_failure_wins() {
        let (pcm, windows) = numbered();
        let together = std::sync::Barrier::new(3);
        let reads = std::sync::atomic::AtomicUsize::new(0);
        let read = |part: &[f32]| {
            reads.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            together.wait();
            Err(vis_inference_c::Error::Audio(if part[0] < 0.015 {
                "first"
            } else {
                "later"
            }))
        };
        let mut pcm = Recording::pcm(&pcm);
        let parts = parts(&mut pcm, &windows).unwrap();
        let row = super::decode(pcm, &parts, None, context(), lanes(3, read), &mut |n| {
            panic!("{n} % of a file that nobody read");
        });
        assert_eq!(row.unwrap_err(), "invalid audio: first");
        assert_eq!(reads.into_inner(), 3);
    }

    fn context() -> Final<'static> {
        static LEXICON: std::sync::LazyLock<crate::lexicon::Lexicon> =
            std::sync::LazyLock::new(Default::default);
        Final {
            mode: TranscriptMode::Clean,
            confidence_method: ConfidenceMethod::default(),
            lexicon: &LEXICON,
            software: false,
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

    // User report: the first two words, or the last one, were on screen and the final dropped them.
    #[test]
    fn a_final_keeps_the_edges_that_the_speaker_saw() {
        let lexicon = crate::lexicon::Lexicon::default();
        let keep = |live: &str, text: &str| keep_seen(live, reading(text), &lexicon).text;
        for (live, text, whole) in [
            (
                "Mam problem z wisem mam problem",
                "Z wisem? Mam problem.",
                "Mam problem z wisem? Mam problem.",
            ),
            (
                "to jest cały tekst teraz",
                "To jest cały tekst.",
                "To jest cały tekst teraz.",
            ),
            ("Mam problem", "Problem.", "Mam problem."),
            // Joined words, corrected words, numbers and repeats are not lost words.
            ("Zrób co mi t", "Zrób commit.", "Zrób commit."),
            ("Dobra sobić to", "Dobra, zrobić to.", "Dobra, zrobić to."),
            ("Mam dwadzieścia pięć", "Mam 25.", "Mam 25."),
            ("To to jest tekst", "To jest tekst.", "To jest tekst."),
            ("Yyy to jest tekst", "To jest tekst.", "To jest tekst."),
            ("", "Tekst.", "Tekst."),
            ("Tekst", "", ""),
        ] {
            assert_eq!(keep(live, text), whole, "{live}");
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
        let joined = super::recover_short_final("Zrób co mi t", "Zrób commit.", &pcm, |_| panic!());
        assert!(joined.is_none());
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

    /// Set VIS_INFER_GIGAAM to the model directory and VIS_INFER_WAV to a speech clip.
    #[test]
    fn a_final_reads_the_same_audio_as_a_file() {
        let (Some(dir), Some(wav)) = (
            std::env::var_os("VIS_INFER_GIGAAM"),
            std::env::var_os("VIS_INFER_WAV"),
        ) else {
            return;
        };
        let model = Model::open(Path::new(&dir)).unwrap();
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
        let (live, _) = stream.finish();
        assert_eq!(live, pcm);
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
}
