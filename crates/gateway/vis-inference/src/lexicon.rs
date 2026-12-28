//! Shared spelling memory for final transcripts and spoken replies. Never learn
//! free text, phonetic guesses or ambiguous names such as Vis from model output.
use std::{borrow::Cow, collections::BTreeSet, fs, path::Path, sync::Mutex};

const TERMS: &[&str] = &[
    "GigaAM",
    "JavaScript",
    "PostgreSQL",
    "SQLite",
    "Parakeet",
    "TypeScript",
    "WebSocket",
    "WebRTC",
    "WebAssembly",
    "OpenAI",
    "GitHub",
    "GitLab",
    "macOS",
    "PyTorch",
];

#[derive(Debug, Default)]
pub(crate) struct Lexicon {
    path: Option<std::path::PathBuf>,
    seen: Mutex<BTreeSet<&'static str>>,
    pub(crate) readings: Mutex<crate::readings::Readings>,
}

fn software_context(clause: &str) -> bool {
    if clause.contains(['"', '„', '«', '`', '/', '=', '\\'])
        || clause.split_whitespace().count() > 14
    {
        return false;
    }
    let lower = clause.to_lowercase();
    let mut words = lower.split(|c: char| !c.is_alphabetic());
    words.any(|w| {
        matches!(
            w,
            "asr"
                | "nvidia"
                | "model"
                | "modelu"
                | "transkrypcji"
                | "dekoder"
                | "testujemy"
                | "testować"
                | "instaluję"
        )
    }) || (lower.contains("sprawdzi") && lower.contains("działa"))
}

fn append_clause(result: &mut String, clause: &str) {
    for token in clause.split_inclusive(char::is_whitespace) {
        let word = token.trim_end_matches([' ', '\t', ',', '.', '!', '?', ';', '\n']);
        if word.eq_ignore_ascii_case("parakit") {
            result.push_str("Parakeet");
            result.push_str(token.trim_start_matches(word));
        } else {
            result.push_str(token);
        }
    }
}

impl Lexicon {
    pub(crate) fn correct_words(&self, words: &mut Vec<crate::TimedWord>) {
        let original = crate::transcript::text(words);
        let Cow::Owned(corrected) = self.recognized(&original) else {
            return;
        };
        let spellings = corrected.split_whitespace().collect::<Vec<_>>();
        // A learned name can combine two spoken words, e.g. "dip sik" into "DeepSeek".
        if spellings.len() + 1 == words.len()
            && let Some(i) = words
                .iter()
                .zip(&spellings)
                .position(|(word, spelling)| !word.text.eq_ignore_ascii_case(spelling))
        {
            let last = words.remove(i + 1);
            words[i].end_seconds = last.end_seconds;
            words[i].confidence = None;
        }
        if words.len() == spellings.len() {
            for (word, spelling) in words.iter_mut().zip(spellings) {
                if !word.text.eq_ignore_ascii_case(spelling) {
                    word.confidence = None;
                }
                spelling.clone_into(&mut word.text);
            }
        }
    }

    /// The Polish Parakit reading recurred across independent synthetic voices.
    /// Require prior evidence of the name and a local software testing context.
    pub(crate) fn recognized<'a>(&self, text: &'a str) -> Cow<'a, str> {
        let spelled = self.spelling(text);
        if let Ok(readings) = self.readings.lock()
            && let Some(fixed) = readings.correct(&spelled)
        {
            return Cow::Owned(fixed);
        }
        if !spelled.contains("parakit") && !spelled.contains("Parakit") {
            return spelled;
        }
        if !self
            .seen
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .contains("Parakeet")
            || crate::live_language::detect(text).as_deref() != Some("pl")
        {
            return spelled;
        }
        // Match a whole, unquoted word in a short technical clause, never a path or identifier.
        let mut result = String::with_capacity(spelled.len());
        for clause in spelled.split_inclusive(['!', '?', ';', '\n']) {
            if !software_context(clause) {
                result.push_str(clause);
                continue;
            }
            append_clause(&mut result, clause);
        }
        Cow::Owned(result)
    }

    pub(crate) fn open(home: &Path) -> Self {
        let path = home.join("speech-vocabulary.txt");
        let saved = fs::read_to_string(&path).unwrap_or_default();
        let seen = TERMS
            .iter()
            .copied()
            .filter(|term| saved.lines().any(|line| line == *term))
            .collect();
        Self {
            path: Some(path),
            seen: Mutex::new(seen),
            readings: Mutex::default(),
        }
    }

    /// Only restore casing after seeing the exact name. Leave URLs, paths,
    /// identifiers and punctuation intact. All replacements have the same byte length.
    pub(crate) fn spelling<'a>(&self, text: &'a str) -> Cow<'a, str> {
        let mut seen = self.seen.lock().unwrap_or_else(|e| e.into_inner());
        let mut changed = false;
        let mut out = Cow::Borrowed(text);
        let mut start = 0usize;
        for part in text.split_inclusive(char::is_whitespace) {
            let word = part.trim_end();
            let tail = word.trim_start_matches(['(', '„', '“', '"', '«']);
            let token = tail.trim_end_matches(['.', ',', ':', ';', '!', '?', ')', '”', '"', '»']);
            let at = start.saturating_add(word.len().saturating_sub(tail.len()));
            start = start.saturating_add(part.len());
            let Some(&term) = TERMS.iter().find(|t| t.eq_ignore_ascii_case(token)) else {
                continue;
            };
            if token == term {
                changed |= seen.insert(term);
            } else if seen.contains(term) {
                out.to_mut()
                    .replace_range(at..at.saturating_add(token.len()), term);
            }
        }
        if changed && let Some(path) = &self.path {
            let names = seen.iter().copied().collect::<Vec<_>>().join("\n");
            // Speech must still work when the home directory is read-only.
            drop(crate::assets::write_atomic(path, names.as_bytes()));
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn learned_name_spans_both_spoken_words_without_moving_its_neighbors() {
        let lex = Lexicon::default();
        for phrase in [
            "Testuję model DeepSeek na laptopie.",
            "Czy model DeepSeek działa poprawnie?",
            "Pobieram model DeepSeek z serwera.",
        ] {
            lex.readings
                .lock()
                .unwrap()
                .observe(phrase, &phrase.replace("DeepSeek", "dip sik"));
        }
        let mut words = "Tutaj model dip sik, działa dobrze."
            .split_whitespace()
            .enumerate()
            .map(|(i, text)| crate::TimedWord {
                text: text.to_owned(),
                start_seconds: i as f64,
                end_seconds: i as f64 + 0.5,
                confidence: Some(0.7),
            })
            .collect();
        lex.correct_words(&mut words);
        assert_eq!(
            crate::transcript::text(&words),
            "Tutaj model DeepSeek, działa dobrze."
        );
        assert_eq!(words[1].end_seconds, 1.5);
        assert_eq!(words[2].start_seconds, 2.);
        assert_eq!(words[2].end_seconds, 3.5);
        assert_eq!(words[2].confidence, None);
        assert_eq!(words[3].start_seconds, 4.);
        assert_eq!(words[3].confidence, Some(0.7));
    }

    #[test]
    fn phonetic_alias_requires_known_name_language_and_context() {
        let lex = Lexicon::default();
        let phrase = "Sprawdzam teraz, jak działa model parakit w naszym systemie.";
        assert_eq!(lex.recognized(phrase), phrase);
        assert_eq!(lex.spelling("Parakeet"), "Parakeet");
        assert_eq!(
            lex.recognized(phrase),
            phrase.replace("parakit", "Parakeet")
        );
        assert_eq!(lex.spelling(phrase), phrase);
        let mut words = phrase
            .split_whitespace()
            .map(|text| crate::TimedWord {
                text: text.to_owned(),
                start_seconds: 0.,
                end_seconds: 1.,
                confidence: Some(0.8),
            })
            .collect();
        lex.correct_words(&mut words);
        assert_eq!(words[5].text, "Parakeet");
        assert_eq!(words[5].confidence, None);
        words[5].text = "parakeet".into();
        words[5].confidence = Some(0.9);
        lex.correct_words(&mut words);
        assert_eq!(words[5].text, "Parakeet");
        assert_eq!(words[5].confidence, Some(0.9));
        for line in [
            "Wczoraj widziałem parakit w ogrodzie.",
            "The model parakit works well in English.",
            "Sprawdzam teraz, jak działa model parakit.txt w naszym systemie.",
            "Sprawdzam teraz, jak działa model `parakit` w naszym systemie.",
        ] {
            assert_eq!(lex.recognized(line), line);
        }
    }

    #[test]
    fn remember_only_known_spellings_across_restarts() {
        let home = crate::assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
        fs::create_dir(&home.0).unwrap();
        let lex = Lexicon::open(&home.0);
        assert_eq!(lex.spelling("sqlite"), "sqlite");
        assert_eq!(
            lex.spelling("PrivateName SQLite, GigaAM!"),
            "PrivateName SQLite, GigaAM!"
        );
        assert_eq!(
            fs::read_to_string(home.0.join("speech-vocabulary.txt")).unwrap(),
            "GigaAM\nSQLite"
        );
        let lex = Lexicon::open(&home.0);
        assert_eq!(
            lex.spelling("Łączę  (sqlite),\n„gigaam”."),
            "Łączę  (SQLite),\n„GigaAM”."
        );
        let literal = "privateName this Viz wis sqlite.db /sqlite my_sqlite https://sqlite";
        assert_eq!(lex.spelling(literal), literal);
    }
}
