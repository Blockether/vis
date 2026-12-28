//! Detect the language of a transcript, and learn the languages that people speak to this Vis.

use fasttext_pure_rs::FastText;
use std::sync::LazyLock;
use vis_gateway_core::ports::SpeechSession;

use crate::AsrResult;

static MODEL: LazyLock<Option<FastText>> = LazyLock::new(|| {
    let bytes =
        vis_codec::compression::decompress(include_bytes!("lid.176.ftz.zst"), 938_013).ok()?;
    FastText::load_from_reader(&bytes[..]).ok()
});

pub(crate) fn detect(text: &str) -> Option<String> {
    prediction(text).map(|(code, _)| code)
}

// fastText scores the decoded text, not the audio. Demand stronger evidence
// before using a prediction to bias another recording.
pub(crate) fn confident(text: &str) -> Option<String> {
    prediction(text).and_then(|(code, score)| (score >= 0.90).then_some(code))
}

fn prediction(text: &str) -> Option<(String, f32)> {
    let sample: String = text.chars().take(100).collect();
    // Initials, numbers and short acknowledgements give little evidence for a switch.
    if sample.chars().filter(|c| c.is_alphabetic()).count() < 4 {
        return None;
    }
    let predictions = MODEL.as_ref()?.predict(&sample, 1, 0.65).ok()?;
    let best = predictions.first()?;
    Some((
        best.label.strip_prefix("__label__")?.to_owned(),
        best.probability,
    ))
}

/// How often this Vis learned a language.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LanguageCount {
    pub code: String,
    pub count: u64,
}

/// What this Vis knows about the languages that people speak to it.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SpokenLanguages {
    /// Learned in this session.
    pub session: Option<String>,
    /// Learned in all sessions, the most used one first.
    pub counts: Vec<LanguageCount>,
}

/// The languages to read a recording in.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Expected {
    pub(crate) first: String,
    /// The usual language of this Vis, when it is another one. The session can have learned a wrong one.
    pub(crate) usual: Option<String>,
    /// One more, for a reading that is weak in the others.
    pub(crate) other: Option<String>,
    /// People speak languages with Latin letters to this Vis, up to a few mistakes in the counts.
    pub(crate) is_latin: bool,
}

/// The languages of [`vis_gateway_core::ports::ASR_LANGUAGES`] that do not use Latin letters.
const OTHER_SCRIPTS: [&str; 9] = ["ba", "be", "hy", "ka", "kk", "ky", "ru", "tg", "tt"];

pub(crate) fn has_other_script(code: &str) -> bool {
    OTHER_SCRIPTS.contains(&code)
}

impl SpokenLanguages {
    /// The language that leads all others. A tie names none.
    pub fn usual(&self) -> Option<&str> {
        match self.counts.as_slice() {
            [first, second, ..] if first.count <= second.count => None,
            counts => counts.first().map(|row| row.code.as_str()),
        }
    }

    /// `None` when nothing tells the language.
    fn expected(&self, title: Option<&str>) -> Option<Expected> {
        let usual = self.usual().filter(|code| supported(code));
        let first = self
            .session
            .as_deref()
            .filter(|code| supported(code))
            .or(usual)
            .map(str::to_owned)
            .or_else(|| confident(title?).filter(|code| supported(code)))?;
        let usual = usual.filter(|code| *code != first);
        let other = self
            .counts
            .iter()
            .map(|row| row.code.as_str())
            .filter(|code| supported(code))
            .chain(["en"])
            .find(|code| *code != first && Some(*code) != usual);
        let count = |counts: &mut dyn Iterator<Item = &LanguageCount>| {
            counts.fold(0_u64, |sum, row| sum.saturating_add(row.count))
        };
        let all = count(&mut self.counts.iter());
        let others = count(&mut self.counts.iter().filter(|row| has_other_script(&row.code)));
        Some(Expected {
            // A short Polish phrase can teach Russian by mistake. Real use has a larger share.
            is_latin: !has_other_script(&first) && others.saturating_mul(10) <= all,
            usual: usual.map(str::to_owned),
            other: other.map(str::to_owned),
            first,
        })
    }
}

/// Where the learned languages live. Called on a speech worker, outside the decoder lock.
pub trait SpokenLanguageStore: Send + Sync {
    fn load_languages(&self, session: &str) -> SpokenLanguages;
    fn save_language(&self, session: &str, language: &str);
}

#[derive(Default)]
pub(crate) struct LanguageMemory(std::sync::OnceLock<Box<dyn SpokenLanguageStore>>);

fn supported(code: &str) -> bool {
    vis_gateway_core::ports::ASR_LANGUAGES.contains(&code)
}

impl LanguageMemory {
    pub(crate) fn bind(&self, store: impl SpokenLanguageStore + 'static) {
        let _ = self.0.set(Box::new(store));
    }

    pub(crate) fn expected(&self, session: &SpeechSession) -> Option<Expected> {
        self.0
            .get()
            .map(|store| store.load_languages(&session.id))
            .unwrap_or_default()
            .expected(session.title.as_deref())
    }

    /// A weak reading can be another language written with the words of this one.
    pub(crate) fn learn(&self, session: &SpeechSession, reading: &AsrResult) {
        if let Some(store) = self.0.get()
            && !reading.score.is_weak()
            && let Some(code) = confident(&reading.text).filter(|code| supported(code))
        {
            store.save_language(&session.id, &code);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn spoken(session: Option<&str>, counts: &[(&str, u64)]) -> SpokenLanguages {
        SpokenLanguages {
            session: session.map(str::to_owned),
            counts: counts
                .iter()
                .map(|(code, count)| LanguageCount {
                    code: (*code).into(),
                    count: *count,
                })
                .collect(),
        }
    }

    #[test]
    fn the_session_comes_before_the_usual_language_and_the_title() {
        let title = Some("Panel domowej szklarni w Visie");
        for (known, title, languages) in [
            (spoken(None, &[]), None, None),
            (spoken(None, &[]), title, Some(("pl", None, Some("en")))),
            (
                spoken(None, &[("de", 2)]),
                title,
                Some(("de", None, Some("en"))),
            ),
            (
                spoken(Some("ru"), &[("pl", 9), ("ru", 1), ("de", 1)]),
                title,
                Some(("ru", Some("pl"), Some("de"))),
            ),
            (
                spoken(Some("en"), &[("en", 3)]),
                None,
                Some(("en", None, None)),
            ),
            // A tie names no usual language. Codes that the recognizer does not know are no help.
            (
                spoken(None, &[("de", 2), ("en", 2)]),
                title,
                Some(("pl", None, Some("de"))),
            ),
            (spoken(None, &[("de", 2), ("en", 2)]), None, None),
            (spoken(Some("ja"), &[("ja", 4)]), None, None),
        ] {
            let expected = known.expected(title);
            let expected = expected.as_ref().map(|expected| {
                (
                    expected.first.as_str(),
                    expected.usual.as_deref(),
                    expected.other.as_deref(),
                )
            });
            assert_eq!(expected, languages, "{known:?}");
        }
    }

    #[test]
    fn a_few_mistakes_do_not_make_another_script_usual() {
        for (known, is_latin) in [
            (spoken(Some("pl"), &[]), true),
            (spoken(Some("pl"), &[("pl", 50), ("ru", 1)]), true),
            (spoken(None, &[("pl", 20), ("ru", 2)]), true),
            (spoken(None, &[("pl", 9), ("en", 5), ("ru", 4)]), false),
            (spoken(Some("ru"), &[("pl", 50)]), false),
        ] {
            assert_eq!(
                known.expected(None).unwrap().is_latin,
                is_latin,
                "{known:?}"
            );
        }
    }
}
