//! Bounded, process-local evidence from synthesized speech. Store no sentences or PCM.
use std::hash::{DefaultHasher, Hash, Hasher};

const LIMIT: usize = 64;
const VOTES: usize = 3;

#[derive(Default)]
pub(crate) struct Readings(Vec<Reading>);

impl std::fmt::Debug for Readings {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Readings")
            .field("count", &self.0.len())
            .finish()
    }
}

struct Reading {
    label: String,
    name: String,
    heard: String,
    contexts: Vec<u64>,
}

fn normalize(text: &str) -> String {
    text.split_whitespace()
        .map(|w| w.trim_matches(['.', ',', '!', '?', ';', ':']))
        .filter(|s| !s.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
        .to_ascii_lowercase()
}

struct Slot<'a> {
    label: &'a str,
    name: &'a str,
    prefix: &'a str,
    rest: &'a str,
}

// A narrow technical scope also prevents a correction in a path, quote or command.
fn slot(text: &str) -> Option<Slot<'_>> {
    if text.len() > 320
        || !text
            .chars()
            .all(|c| c.is_alphabetic() || " ,.!?;:".contains(c))
        || text.split_whitespace().count() < 4
    {
        return None;
    }
    let mut found = None;
    let mut rest = text;
    for label in text.split_whitespace() {
        rest = rest.trim_start().strip_prefix(label)?.trim_start();
        if !matches!(
            label.to_ascii_lowercase().as_str(),
            "model"
                | "projekt"
                | "pakiet"
                | "biblioteka"
                | "framework"
                | "library"
                | "package"
                | "project"
        ) {
            continue;
        }
        if found.is_some() {
            return None;
        }
        let prefix = text.strip_suffix(rest)?;
        let name = rest
            .split_whitespace()
            .next()?
            .trim_end_matches(['.', ',', '!', '?', ';', ':']);
        found = Some(Slot {
            label,
            name,
            prefix,
            rest,
        });
    }
    found
}

fn name_shape(token: &str) -> bool {
    let name = token.as_bytes();
    (6..=24).contains(&name.len())
        && name.iter().all(u8::is_ascii_alphabetic)
        && name
            .windows(2)
            .any(|p| matches!(p, [a,b] if a.is_ascii_lowercase() && b.is_ascii_uppercase()))
}

// A rough sound key only vetoes observations. Never use it to look up a correction.
fn sound(word: &str) -> String {
    word.to_ascii_lowercase()
        .replace(' ', "")
        .replace("ee", "i")
        .replace("ph", "f")
        .replace("sh", "sz")
        .replace("ch", "cz")
        .replace('v', "w")
        .replace("ck", "k")
}

fn fingerprint(text: &str) -> u64 {
    let mut hash = DefaultHasher::new();
    text.hash(&mut hash);
    hash.finish()
}

impl Slot<'_> {
    fn alias(&self, raw: &str) -> Option<String> {
        let before = normalize(self.prefix) + " ";
        let after = normalize(self.rest.strip_prefix(self.name)?);
        let heard = normalize(raw);
        let mut alias = heard.strip_prefix(&before)?;
        if !after.is_empty() {
            alias = alias.strip_suffix(&after)?.strip_suffix(' ')?;
        }
        if alias.split_whitespace().count() > 2 || sound(alias) != sound(self.name) {
            return None;
        }
        Some(alias.to_owned())
    }

    fn accepts(&self, row: &Reading) -> bool {
        if !self.label.eq_ignore_ascii_case(&row.label) {
            return false;
        }
        let Some((word, tail)) = self.rest.split_at_checked(row.heard.len()) else {
            return false;
        };
        word.eq_ignore_ascii_case(&row.heard)
            && tail
                .split(' ')
                .next()
                .is_some_and(|s| s.chars().all(|c| ".,!?;:".contains(c)))
    }
}

impl Readings {
    pub(crate) fn needs_audio(&self, text: &str) -> bool {
        let Some(s) = slot(text).filter(|s| name_shape(s.name)) else {
            return false;
        };
        let context = fingerprint(&normalize(text));
        let mut known = false;
        for row in self
            .0
            .iter()
            .filter(|r| r.name == s.name && r.label.eq_ignore_ascii_case(s.label))
        {
            if row.contexts.len() == VOTES || row.contexts.contains(&context) {
                return false;
            }
            known = true;
        }
        known || self.0.len() < LIMIT
    }

    pub(crate) fn observe(&mut self, text: &str, raw: &str) {
        let Some(s) = slot(text).filter(|s| name_shape(s.name)) else {
            return;
        };
        let Some(alias) = s.alias(raw) else { return };
        let label = s.label.to_ascii_lowercase();
        let context = fingerprint(&normalize(text));
        if let Some(row) = self
            .0
            .iter_mut()
            .find(|r| r.label == label && r.name == s.name && r.heard == alias)
        {
            if row.contexts.len() < VOTES && !row.contexts.contains(&context) {
                row.contexts.push(context);
            }
        } else if self.0.len() < LIMIT {
            self.0.push(Reading {
                label,
                name: s.name.to_owned(),
                heard: alias,
                contexts: vec![context],
            });
        }
    }

    pub(crate) fn correct(&self, text: &str) -> Option<String> {
        if self.0.is_empty() {
            return None;
        }
        let s = slot(text)?;
        let mut matches = self.0.iter().filter(|r| s.accepts(r));
        let row = matches.next()?;
        let (word, tail) = s.rest.split_at_checked(row.heard.len())?;
        if matches.next().is_some() || row.contexts.len() < VOTES || word == row.name {
            return None;
        }
        Some(format!("{}{}{tail}", s.prefix, row.name))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLES: [&str; 3] = [
        "Dzisiaj testujemy model DeepSeek na laptopie.",
        "Czy model DeepSeek działa poprawnie?",
        "Pobieram teraz model DeepSeek z serwera.",
    ];

    #[test]
    fn learns_only_repeated_aligned_readings_in_the_same_context() {
        let mut memory = Readings::default();
        let line = "Tutaj  model dip sik, działa dobrze.";
        let mut teach = |text: &str| memory.observe(text, &text.replace("DeepSeek", "dip sik"));
        for _ in 0..5 {
            teach(EXAMPLES[0]);
        }
        teach(EXAMPLES[1]);
        assert!(!memory.needs_audio(EXAMPLES[0]));
        assert!(memory.needs_audio(EXAMPLES[2]));
        memory.observe(EXAMPLES[2], "Pobieram model dip sik z serwera.");
        assert_eq!(memory.correct(line), None);
        memory.observe(EXAMPLES[2], "Pobieram teraz model dip sik z serwera.");
        assert!(!memory.needs_audio("Teraz model DeepSeek jest dostępny."));
        assert_eq!(
            memory.correct(line).as_deref(),
            Some("Tutaj  model DeepSeek, działa dobrze.")
        );
        for other in [
            "Tutaj dip sik, działa dobrze.",
            "Tutaj model dip sik.txt działa dobrze.",
            "Tutaj model `dip sik` działa dobrze.",
            "Tutaj model dip sikret działa dobrze.",
            "Tutaj projekt dip sik działa dobrze.",
        ] {
            assert_eq!(memory.correct(other), None, "{other}");
        }
        for text in EXAMPLES {
            memory.observe(
                &text.replace("DeepSeek", "DipSik"),
                &text.replace("DeepSeek", "dip sik"),
            );
        }
        assert_eq!(memory.correct(line), None);
    }

    #[test]
    fn refuses_unrelated_words_and_private_identifiers() {
        let mut memory = Readings::default();
        for text in EXAMPLES {
            memory.observe(text, &text.replace("DeepSeek", "this"));
        }
        assert_eq!(memory.correct("Czy model this działa?"), None);
        for text in [
            "To jest mój DeepSeek.",
            "Tu model ApiKey123 działa.",
            "Tu model /DeepSeek działa.",
            "Tu model `DeepSeek` działa.",
            "Tu model ordinary działa.",
        ] {
            assert!(!memory.needs_audio(text));
        }
    }
}
