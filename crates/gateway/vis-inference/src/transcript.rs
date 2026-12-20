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

fn text(words: &[TimedWord]) -> String {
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

    /// GigaAM currently returns text per window. Estimate word times within each window.
    pub(crate) fn from_windows(chunks: &[(f64, f64, String)]) -> Self {
        let mut cleaned = Vec::new();
        for (start, end, text) in chunks {
            let count = text.chars().count() as f64;
            let timed = text
                .chars()
                .enumerate()
                .map(|(i, c)| (c, start + (end - start) * (i as f64 + 0.5) / count))
                .collect::<Vec<_>>();
            cleaned.extend(clean(words(&timed)));
        }
        Self::from_words(cleaned, None)
    }
}

fn words(timed: &[(char, f64)]) -> Vec<TimedWord> {
    let mut words = Vec::new();
    let mut i = 0;
    while i < timed.len() {
        if timed[i].0.is_whitespace() {
            i += 1;
            continue;
        }
        if let Some(end) = skip_tag(timed, i) {
            i = end;
            continue;
        }
        let start = i;
        let mut word = String::new();
        while i < timed.len() && !timed[i].0.is_whitespace() && skip_tag(timed, i).is_none() {
            word.push(timed[i].0);
            i += 1;
        }
        words.push(TimedWord {
            text: word,
            start_seconds: timed[start].1,
            end_seconds: timed[i - 1].1,
            confidence: None,
        });
    }
    words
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

    #[test]
    fn boundary_preserves_repetition_and_earlier_punctuation() {
        let text = "Słuchaj! To to to to jest mój dom. Bardzo bardzo lubię to.";
        let row = AsrResult::from_windows(&[(0., 6., text.into())]);
        assert_eq!(row.text, text);
    }

    #[test]
    fn separate_windows_keep_words_and_repeated_speech_after_a_pause() {
        let row = AsrResult::from_windows(&[(1.0, 2.0, "Tak".into()), (8.0, 9.0, "Tak".into())]);
        assert_eq!(row.text, "Tak Tak");
        assert!(row.segments()[1].start_seconds >= 8.0);
    }

    #[test]
    fn timed_repetitions_stay_and_sentences_split() {
        let row = AsrResult::from_windows(&[(2.0, 4.0, "Um I I transcribe. Hello!".into())]);
        assert_eq!(row.text, "I I transcribe. Hello!");
        let segments = row.segments();
        assert_eq!(segments.len(), 2);
        assert_eq!(segments[0].text, "I I transcribe.");
        assert!(segments[0].start_seconds >= 2.0);
        assert!(segments[1].end_seconds <= 4.0);
    }

    #[test]
    fn cleanup_drops_fillers() {
        let row =
            AsrResult::from_windows(&[(0.0, 3.0, "Um, you know, I mean, we we did it!".into())]);
        assert_eq!(row.text, "we we did it!");
        assert!(row.words.iter().all(|word| word.confidence.is_none()));
        assert!(row.language.is_none());
    }
}
