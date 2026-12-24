//! The blocks of a reply. `vis-gen` writes the types from `contract/schema/content.json`.

include!("content_gen.rs");

impl Block {
    /// The Markdown of a prose block.
    #[must_use]
    pub fn prose(&self) -> Option<&str> {
        if let Self::Prose { markdown, .. } = self {
            Some(markdown)
        } else {
            None
        }
    }

    /// The words of the answer that this block shows or speaks.
    #[must_use]
    pub fn words(&self) -> Option<&str> {
        match self {
            Self::Prose { markdown, .. } | Self::Visual { markdown, .. } => Some(markdown),
            Self::Speech { text, .. } | Self::Conversation { text, .. } => Some(text),
            Self::Silence { .. }
            | Self::Code(_)
            | Self::Tool(_)
            | Self::Reasoning(_)
            | Self::Error(_)
            | Self::Attachment { .. }
            | Self::Notice { .. } => None,
        }
    }
}
