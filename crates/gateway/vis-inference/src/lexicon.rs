//! Shared spelling memory for final transcripts and spoken replies. Never learn
//! free text, phonetic guesses or ambiguous names such as Vis from model output.
use std::{borrow::Cow, collections::BTreeSet, fs, path::Path, sync::Mutex};

const TERMS: &[&str] = &[
    "GigaAM",
    "JavaScript",
    "PostgreSQL",
    "SQLite",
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
}

impl Lexicon {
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
            drop(crate::voice::write_atomic(path, names.as_bytes()));
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
