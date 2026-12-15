//! Language of spoken replies, independent of the microphone language.

use fasttext_pure_rs::FastText;
use std::sync::{Arc, LazyLock, Mutex};

static MODEL: LazyLock<Option<FastText>> =
    LazyLock::new(|| FastText::load_from_reader(&include_bytes!("lid.176.ftz")[..]).ok());

pub(crate) fn detect(text: &str) -> Option<String> {
    let sample: String = text.chars().take(100).collect();
    // Initials, numbers and short acknowledgements give little evidence for a switch.
    if sample.chars().filter(|c| c.is_alphabetic()).count() < 4 {
        return None;
    }
    let predictions = MODEL.as_ref()?.predict(&sample, 1, 0.65).ok()?;
    Some(
        predictions
            .first()?
            .label
            .strip_prefix("__label__")?
            .to_owned(),
    )
}

/// One playback session. Only the read-only fastText model is shared across sessions.
#[derive(Clone, Debug, Default)]
pub struct LiveLanguage(Arc<Mutex<Option<String>>>);

impl LiveLanguage {
    pub fn new(hint: Option<String>) -> Self {
        Self(Arc::new(Mutex::new(hint)))
    }

    pub(crate) fn for_sentence(&self, text: &str) -> String {
        let detected = detect(text);
        let mut last = self.0.lock().unwrap_or_else(|err| err.into_inner());
        if detected.is_some() {
            *last = detected;
        }
        last.as_deref().unwrap_or("na").to_owned()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn live_language_tracks_the_reply_not_the_microphone() {
        let language = LiveLanguage::new(Some("en".into()));
        assert_eq!(language.for_sentence("OK."), "en");
        assert_eq!(
            language.for_sentence("Dzień dobry, jak mogę ci dzisiaj pomóc?"),
            "pl"
        );
        assert_eq!(language.clone().for_sentence("42."), "pl");
        assert_eq!(
            language.for_sentence("Oggi ti racconto una storia molto interessante."),
            "it"
        );
        assert_eq!(
            language.for_sentence("Now I will tell you the same story in English."),
            "en"
        );
        assert_eq!(LiveLanguage::default().for_sentence("OK."), "na");
    }
}
