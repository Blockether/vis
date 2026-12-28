//! Which language a recording is read in. The model reads best when it knows the language, so the known ones come
//! first. The confidence of the readings decides between them.

use super::DecodeResult;
use crate::{
    AsrResult,
    live_language::{Expected, confident, has_other_script},
};
use vis_inference_c::{Reading, TokenEmission};

/// A mean log confidence below this makes a reading weak. Measured on 2026-12-28 with synthetic speech: right readings
/// in the right language score above it. So do most readings in a wrong language, because the model often hears the
/// right one anyway. The limit finds only readings that are really bad.
const WEAK: f32 = -0.35;

/// How sure the recognizer is of a reading: the log confidences of its tokens. Long and short readings compare by
/// the mean.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub(crate) struct Score {
    sum: f32,
    tokens: f32,
}

impl Score {
    pub(super) fn of(tokens: &[TokenEmission]) -> Self {
        Self::sum(tokens.iter().map(|token| token.confidence))
    }

    fn sum(confidences: impl Iterator<Item = f32>) -> Self {
        let mut score = Self::default();
        for confidence in confidences {
            // A score of zero must not make the whole sum infinite.
            score.sum += confidence.max(1e-6).ln();
            score.tokens += 1.;
        }
        score
    }

    /// A preferred word fits the sound less well than the word that it replaced. That says nothing about the language.
    pub(super) fn of_reading(reading: &Reading) -> Self {
        if reading.plain.is_empty() {
            return Self::of(&reading.tokens);
        }
        Self::sum(reading.plain.iter().copied())
    }

    /// Nothing read is the least sure reading.
    fn mean(self) -> f32 {
        if self.tokens > 0. {
            self.sum / self.tokens
        } else {
            f32::NEG_INFINITY
        }
    }

    pub(crate) fn is_weak(self) -> bool {
        self.mean() < WEAK
    }

    pub(super) fn add(&mut self, other: Self) {
        self.sum += other.sum;
        self.tokens += other.tokens;
    }
}

fn is_cyrillic(c: char) -> bool {
    ('\u{400}'..='\u{52f}').contains(&c)
}

/// For a speaker of languages with Latin letters: Cyrillic letters in a weak reading are a mistake, such as "Нема"
/// for "Nie ma". So are a few words that do not clearly belong to a language with Cyrillic letters.
pub(super) fn is_wrong_script(reading: &Reading) -> bool {
    reading.text.contains(is_cyrillic)
        && (Score::of_reading(reading).is_weak()
            || (reading.text.split_whitespace().count() < 4
                && !confident(&reading.text).is_some_and(|code| has_other_script(&code))))
}

/// How Polish writes the sound of a small Cyrillic letter.
pub(super) fn polish_letters(c: char) -> Option<&'static str> {
    Some(match c {
        'а' => "a",
        'б' => "b",
        'в' => "w",
        'г' => "g",
        'д' => "d",
        'е' | 'э' => "e",
        'ё' => "jo",
        'ж' => "ż",
        'з' => "z",
        'и' | 'і' => "i",
        'й' => "j",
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
        'ц' => "c",
        'ч' => "cz",
        'ш' => "sz",
        'щ' => "szcz",
        'ъ' | 'ь' => "",
        'ы' => "y",
        'ю' => "ju",
        'я' => "ja",
        _ => return None,
    })
}

/// The recognizer can be sure of "Давай" when a Polish speaker says "Dawaj". A reading with a letter that has no
/// Polish spelling stays as it is: a mix of two alphabets is worse than either.
pub(super) fn write_in_polish(reading: &mut AsrResult) {
    let small = |c: char| c.to_lowercase().next().unwrap_or(c);
    if reading
        .text
        .chars()
        .any(|c| is_cyrillic(c) && polish_letters(small(c)).is_none())
    {
        return;
    }
    let write = |text: &mut String| {
        *text = text
            .chars()
            .map(|c| {
                let Some(letters) = polish_letters(small(c)) else {
                    return c.to_string();
                };
                if c.is_lowercase() {
                    return letters.to_owned();
                }
                let (first, rest) =
                    letters.split_at(letters.chars().next().map_or(0, char::len_utf8));
                first.to_uppercase() + rest
            })
            .collect();
    };
    write(&mut reading.text);
    for word in &mut reading.words {
        write(&mut word.text);
    }
}

/// Reads in the expected languages and keeps the surest reading. `read` takes a language, or `None` to detect it.
pub(super) fn surest(
    expected: &Expected,
    has_voice: impl FnOnce() -> bool,
    mut read: impl FnMut(Option<&str>) -> DecodeResult,
) -> DecodeResult {
    let mut best = read(Some(&expected.first))?;
    // No language finds words in a cough.
    if best.text.is_empty() && !has_voice() {
        return Ok(best);
    }
    // Told to expect Russian, the model writes every language in Cyrillic letters and is sure of it.
    let detects = expected.usual.is_none() && has_other_script(&expected.first);
    if let Some(usual) = &expected.usual {
        best = surer(best, read(Some(usual)));
    }
    if detects {
        best = surer(best, read(None));
    }
    if best.score.is_weak() {
        if !detects {
            best = surer(best, read(None));
        }
        if let Some(other) = &expected.other {
            best = surer(best, read(Some(other)));
        }
    }
    Ok(best)
}

/// The first reading stays on a tie and when the second one fails.
fn surer(best: AsrResult, next: DecodeResult) -> AsrResult {
    match next {
        Ok(next) if next.score.mean() > best.score.mean() => next,
        _ => best,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tokens(count: usize, confidence: f32) -> Vec<TokenEmission> {
        (0..count)
            .map(|_| TokenEmission {
                id: 0,
                bytes: 0..0,
                time_ms: 0,
                confidence,
            })
            .collect()
    }

    #[test]
    fn asks_for_more_languages_only_when_the_known_ones_read_badly() {
        let expected = |first: &str, usual: Option<&str>| Expected {
            first: first.into(),
            usual: usual.map(str::to_owned),
            other: Some("de".into()),
            is_latin: false,
        };
        let read = |expected: &Expected, scores: [f32; 4]| {
            let mut asked = Vec::new();
            let best = surest(
                expected,
                || true,
                |code| {
                    let index = asked.len();
                    asked.push(code.map(str::to_owned));
                    Ok(AsrResult {
                        text: index.to_string(),
                        score: Score::of(&tokens(5, scores[index])),
                        ..AsrResult::default()
                    })
                },
            )
            .unwrap();
            (best.text, asked.len())
        };
        let choose = |scores| read(&expected("en", Some("pl")), scores);
        // The session learned a wrong language: the usual one reads better.
        assert_eq!(choose([0.5, 0.9, 0.0, 0.0]), ("1".into(), 2));
        assert_eq!(choose([0.9, 0.5, 0.0, 0.0]), ("0".into(), 2));
        // Both are weak, so the detected language and one more get a try.
        assert_eq!(choose([0.5, 0.5, 0.6, 0.9]), ("3".into(), 4));
        assert_eq!(choose([0.6, 0.5, 0.5, 0.5]), ("0".into(), 4));
        assert_eq!(read(&expected("en", None), [0.9; 4]), ("0".into(), 1));
        // Russian letters do not show that the speech is Russian.
        let russian = expected("ru", None);
        assert_eq!(read(&russian, [0.8, 0.9, 0.0, 0.0]), ("1".into(), 2));
        assert_eq!(read(&russian, [0.5, 0.5, 0.9, 0.0]), ("2".into(), 3));
        // A cough is not read again.
        let mut asked = 0;
        surest(
            &russian,
            || false,
            |_| {
                asked += 1;
                Ok(AsrResult::default())
            },
        )
        .unwrap();
        assert_eq!(asked, 1);
    }

    #[test]
    fn writes_a_short_cyrillic_reading_in_polish() {
        let mut reading = AsrResult {
            text: "Давай. Вроць, ok?".into(),
            words: vec![crate::TimedWord {
                text: "Чемu".into(),
                start_seconds: 0.,
                end_seconds: 1.,
                confidence: None,
            }],
            ..AsrResult::default()
        };
        write_in_polish(&mut reading);
        assert_eq!(reading.text, "Dawaj. Wroc, ok?");
        assert_eq!(reading.words[0].text, "Czemu");
        // Kazakh letters have no Polish spelling.
        reading.text = "Иә, да.".into();
        write_in_polish(&mut reading);
        assert_eq!(reading.text, "Иә, да.");
    }

    #[test]
    fn a_preferred_word_says_nothing_about_the_language() {
        let reading = Reading {
            text: "Zrób commit.".into(),
            tokens: tokens(4, 0.01),
            plain: vec![0.9; 4],
        };
        assert!(Score::of(&reading.tokens).is_weak());
        assert!(!Score::of_reading(&reading).is_weak());
    }

    #[test]
    fn cyrillic_counts_as_a_mistake_only_in_a_short_or_weak_reading() {
        let is_wrong = |text: &str, confidence: f32| {
            is_wrong_script(&Reading {
                plain: Vec::new(),
                text: text.into(),
                tokens: tokens(8, confidence),
            })
        };
        assert!(is_wrong("Нема.", 0.99));
        assert!(is_wrong("No i цо teraz robimy?", 0.5));
        assert!(is_wrong("Покажи мне ошибки.", 0.5));
        assert!(!is_wrong("Покажи мне ошибки.", 0.9));
        assert!(!is_wrong("Nie ma.", 0.5));
        assert!(!is_wrong(
            "Проверь, пожалуйста, почему сервер не отвечает.",
            0.9
        ));
    }
}
