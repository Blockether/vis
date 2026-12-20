//! Shared speech recognition output. A text-only engine leaves the word list empty.
use std::ops::Range;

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
    /// Absent when the engine does not score individual words.
    pub confidence: Option<f32>,
}

#[derive(Debug, PartialEq)]
pub struct TranscriptSegment {
    pub text: String,
    pub start_seconds: f64,
    pub end_seconds: f64,
}

fn outer(text: &str) -> &str {
    text.trim_matches(|c: char| !c.is_alphanumeric() && !c.is_whitespace())
}

fn comparable(word: &TimedWord) -> String {
    outer(&word.text).to_lowercase()
}

fn clean(words: Vec<TimedWord>) -> Vec<TimedWord> {
    let mut input = words.into_iter().peekable();
    let mut words = Vec::new();
    while let Some(word) = input.next() {
        let key = comparable(&word);
        let paired = match key.as_str() {
            "you" => Some("know"),
            "i" => Some("mean"),
            _ => None,
        };
        if let Some(pair) = paired
            && input.peek().is_some_and(|next| comparable(next) == pair)
        {
            input.next();
        } else if !word.text.trim().is_empty()
            && !matches!(
                key.as_str(),
                "ah" | "eh" | "er" | "erm" | "hm" | "hmm" | "mm" | "uh" | "um" | "huh"
            )
        {
            words.push(word);
        }
    }
    words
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

    pub(crate) fn from_windows(windows: impl IntoIterator<Item = Vec<TimedWord>>) -> Self {
        Self::from_words(windows.into_iter().flat_map(clean).collect(), None)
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
    fn boundary_preserves_repetition_and_earlier_punctuation() {
        let text = "Słuchaj! To to to to jest mój dom. Bardzo bardzo lubię to.";
        let row = AsrResult::from_windows([line(0., text)]);
        assert_eq!(row.text, text);
    }

    #[test]
    fn separate_windows_keep_words_and_repeated_speech_after_a_pause() {
        let row = AsrResult::from_windows([line(1., "Tak"), line(8., "Tak")]);
        assert_eq!(row.text, "Tak Tak");
        assert!(row.segments()[1].start_seconds >= 8.0);
    }

    #[test]
    fn timed_repetitions_stay_and_sentences_split() {
        let row = AsrResult::from_windows([line(2., "Um I I transcribe. Hello!")]);
        assert_eq!(row.text, "I I transcribe. Hello!");
        let segments = row.segments();
        assert_eq!(segments.len(), 2);
        assert_eq!(segments[0].text, "I I transcribe.");
        assert!(segments[0].start_seconds >= 2.0);
        assert!(segments[1].end_seconds <= 4.0);
    }

    #[test]
    fn cleanup_drops_fillers() {
        let row = AsrResult::from_windows([line(0., "Um, you know, I mean, we we did it!")]);
        assert_eq!(row.text, "we we did it!");
        assert!(row.words.iter().all(|word| word.confidence.is_none()));
        assert!(row.language.is_none());
    }
}
