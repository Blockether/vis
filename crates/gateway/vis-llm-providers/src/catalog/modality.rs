//! What a model reads or writes.
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::{borrow::Cow, cmp::Ordering, collections::BTreeSet};
use vis_contract::foreign::texts;

/// One kind of content. A provider can name a kind that Vis does not use.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Modality {
    Audio,
    File,
    Image,
    Pdf,
    Text,
    Video,
    Other(String),
}

impl Modality {
    pub fn word(&self) -> &str {
        match self {
            Self::Audio => "audio",
            Self::File => "file",
            Self::Image => "image",
            Self::Pdf => "pdf",
            Self::Text => "text",
            Self::Video => "video",
            Self::Other(word) => word,
        }
    }
}

impl From<Cow<'_, str>> for Modality {
    fn from(word: Cow<'_, str>) -> Self {
        match &*word {
            "audio" => Self::Audio,
            "file" => Self::File,
            "image" => Self::Image,
            "pdf" => Self::Pdf,
            "text" => Self::Text,
            "video" => Self::Video,
            _ => Self::Other(word.into_owned()),
        }
    }
}

/// The order of the words, so that a list on the wire is sorted.
impl Ord for Modality {
    fn cmp(&self, other: &Self) -> Ordering {
        self.word().cmp(other.word())
    }
}

impl PartialOrd for Modality {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Serialize for Modality {
    fn serialize<S: Serializer>(&self, to: S) -> Result<S::Ok, S::Error> {
        to.serialize_str(self.word())
    }
}

impl<'de> Deserialize<'de> for Modality {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        Cow::<str>::deserialize(from).map(Self::from)
    }
}

/// The words of a list that are more than spaces.
pub fn modalities<'de, D: Deserializer<'de>>(from: D) -> Result<BTreeSet<Modality>, D::Error> {
    let words = texts(from)?.into_iter();
    let words = words.filter(|word| !word.trim().is_empty());
    Ok(words.map(Modality::from).collect())
}
