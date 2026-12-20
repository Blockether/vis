//! Shared speech recognition output. A text-only engine leaves the word list empty.
use crate::lexicon::Lexicon;
use std::ops::Range;

/// Text processing after recognition and boundary repair.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum TranscriptMode {
    /// Keep the words and timings returned by the recognizer.
    #[default]
    Verbatim,
    /// Apply spelling corrections and remove fillers in each window.
    Clean,
}

/// How to combine token scores for one word.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum ConfidenceMethod {
    #[default]
    Geometric,
    Arithmetic,
}

#[derive(Debug, Default, PartialEq)]
pub struct AsrResult {
    pub text: String,
    pub words: Vec<TimedWord>,
    /// Language reported by the recognizer, if available.
    pub language: Option<String>,
    /// Speech detector intervals on the original recording, with exclusive ends.
    pub speech_spans_ms: Option<Vec<Range<u64>>>,
}

/// Keep fractional seconds until after segmentation. Rounding can move a pause across a cut.
#[derive(Debug, PartialEq)]
pub struct TimedWord {
    pub text: String,
    pub start_seconds: f64,
    pub end_seconds: f64,
    /// Absent if the engine has no score or a spelling correction replaced the word.
    pub confidence: Option<f32>,
}

#[derive(Debug, PartialEq)]
pub struct TranscriptSegment {
    pub text: String,
    pub start_seconds: f64,
    pub end_seconds: f64,
}

pub(crate) fn text(words: &[TimedWord]) -> String {
    words
        .iter()
        .map(|word| word.text.as_str())
        .collect::<Vec<_>>()
        .join(" ")
        .trim()
        .to_owned()
}

impl AsrResult {
    pub fn text_only(text: String) -> Self {
        Self {
            text,
            ..Self::default()
        }
    }

    pub fn from_words(words: Vec<TimedWord>, language: Option<String>) -> Self {
        Self {
            text: text(&words),
            words,
            language,
            speech_spans_ms: None,
        }
    }

    /// Group words on the original recording clock, in seconds.
    pub fn segments(&self) -> Vec<TranscriptSegment> {
        let words = &self.words;
        let mut out = Vec::new();
        let mut start = 0;
        let mut push = |line: &[TimedWord]| {
            out.push(TranscriptSegment {
                text: text(line),
                start_seconds: line[0].start_seconds,
                end_seconds: line
                    .iter()
                    .map(|w| w.end_seconds)
                    .fold(f64::NEG_INFINITY, f64::max),
            });
        };
        for (i, word) in words.iter().enumerate() {
            if i > start {
                let end = words[i - 1].end_seconds;
                if word.start_seconds - end > 0.8
                    || i - start >= 24
                    || end - words[start].start_seconds > 12.0
                {
                    push(&words[start..i]);
                    start = i;
                }
            }
            if word
                .text
                .trim_end_matches(['\'', '"', '”', '’', ')'])
                .ends_with(['.', '!', '?', '…'])
            {
                push(&words[start..=i]);
                start = i + 1;
            }
        }
        if start < words.len() {
            push(&words[start..]);
        }
        out
    }

    pub(crate) fn from_windows(
        windows: impl IntoIterator<Item = Vec<TimedWord>>,
        mode: TranscriptMode,
        language: Option<&str>,
        lexicon: &Lexicon,
    ) -> Self {
        let words = windows.into_iter().flat_map(|mut words| match mode {
            TranscriptMode::Verbatim => words,
            TranscriptMode::Clean => {
                lexicon.correct_words(&mut words);
                crate::fillers::remove(&mut words, language);
                words
            }
        });
        Self::from_words(words.collect(), None)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn supplied_word_times_survive_segmentation_without_rounding_the_pause() {
        let word = |text: &str, start_seconds, end_seconds| TimedWord {
            text: text.into(),
            start_seconds,
            end_seconds,
            confidence: Some(0.9),
        };
        let result = AsrResult::from_words(
            vec![word("Tak", 0.1, 0.4), word("dalej", 1.2001, 1.8)],
            Some("pl".into()),
        );
        assert_eq!(result.text, "Tak dalej");
        assert_eq!(result.language.as_deref(), Some("pl"));
        assert_eq!(result.words[1].confidence, Some(0.9));
        let segments = result.segments();
        assert_eq!(segments.len(), 2);
        assert_eq!(segments[1].start_seconds, 1.2001);
    }

    fn line(start: f64, text: &str) -> Vec<TimedWord> {
        text.split_whitespace()
            .map(|word| TimedWord {
                text: word.into(),
                start_seconds: start,
                end_seconds: start + 0.1,
                confidence: None,
            })
            .collect()
    }

    #[test]
    fn verbatim_keeps_a_whole_reply_and_its_timing() {
        let row = AsrResult::from_windows(
            [line(1., "Hmm.")],
            TranscriptMode::default(),
            Some("pl"),
            &Lexicon::default(),
        );
        assert_eq!(row.text, "Hmm.");
        assert_eq!(row.words, line(1., "Hmm."));
        assert_eq!(row.segments()[0].text, "Hmm.");
    }

    fn cleaned(windows: impl IntoIterator<Item = Vec<TimedWord>>) -> AsrResult {
        AsrResult::from_windows(windows, TranscriptMode::Clean, None, &Lexicon::default())
    }

    #[test]
    fn only_clean_applies_spelling_and_filler_rules_within_each_window() {
        let lexicon = Lexicon::default();
        lexicon.spelling("GitHub");
        let windows = || {
            [
                line(0., "Hm, nie wiem."),
                line(1., "Tak, tak, tak."),
                line(2., "Yyy, github."),
                line(3., "Hmm."),
            ]
        };
        let raw =
            AsrResult::from_windows(windows(), TranscriptMode::Verbatim, Some("pl"), &lexicon);
        assert_eq!(raw.text, "Hm, nie wiem. Tak, tak, tak. Yyy, github. Hmm.");
        let clean = AsrResult::from_windows(windows(), TranscriptMode::Clean, Some("pl"), &lexicon);
        assert_eq!(clean.text, "nie wiem. Tak, tak, tak. GitHub.");
        assert_eq!(clean.words.last().unwrap().start_seconds, 2.);
        assert_eq!(clean.segments().last().unwrap().text, "GitHub.");
    }

    #[test]
    fn boundary_preserves_repetition_and_earlier_punctuation() {
        let text = "Słuchaj! To to to to jest mój dom. Bardzo bardzo lubię to.";
        let row = cleaned([line(0., text)]);
        assert_eq!(row.text, text);
    }

    #[test]
    fn separate_windows_keep_words_and_repeated_speech_after_a_pause() {
        let row = cleaned([line(1., "Tak"), line(8., "Tak")]);
        assert_eq!(row.text, "Tak Tak");
        assert!(row.segments()[1].start_seconds >= 8.0);
    }

    #[test]
    fn timed_repetitions_stay_and_sentences_split() {
        let row = cleaned([line(2., "Umm I I transcribe. Hello!")]);
        assert_eq!(row.text, "I I transcribe. Hello!");
        let segments = row.segments();
        assert_eq!(segments.len(), 2);
        assert_eq!(segments[0].text, "I I transcribe.");
        assert!(segments[0].start_seconds >= 2.0);
        assert!(segments[1].end_seconds <= 4.0);
    }

    #[test]
    fn clean_keeps_german_words_and_short_ambiguous_replies() {
        let row = cleaned([line(0., "Er kommt um drei."), line(2., "Um.")]);
        assert_eq!(row.text, "Er kommt um drei. Um.");
    }

    #[test]
    fn auto_cleanup_detects_language_per_window() {
        let row = cleaned([
            line(0., "Yyy, dzień dobry, jak mogę ci dzisiaj pomóc?"),
            line(4., "Um, now I will tell you the same story in English."),
            line(8., "Uhh, Um."),
        ]);
        assert_eq!(
            row.text,
            "dzień dobry, jak mogę ci dzisiaj pomóc? now I will tell you the same story in English. Um."
        );
    }

    #[test]
    fn english_cleanup_preserves_meaningful_phrases() {
        let row = AsrResult::from_windows(
            [line(0., "Um, erm, do you know what I mean?")],
            TranscriptMode::Clean,
            Some("en"),
            &Lexicon::default(),
        );
        assert_eq!(row.text, "do you know what I mean?");
        assert!(row.words.iter().all(|word| word.confidence.is_none()));
        assert!(row.language.is_none());
    }
}
