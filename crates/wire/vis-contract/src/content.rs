//! The blocks of a reply. `vis-gen` writes the types from `contract/schema/content.json`.

include!("content_gen.rs");

/// The text of an answer for search, alerts and run receipts.
#[must_use]
pub fn text(blocks: &[Block]) -> String {
    let parts: Vec<_> = blocks.iter().filter_map(Block::text).collect();
    parts.join("\n\n")
}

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

    /// The text of the block. The output of a tool that is not text shows as JSON.
    fn text(&self) -> Option<std::borrow::Cow<'_, str>> {
        let text = match self {
            Self::Prose { markdown, .. } | Self::Visual { markdown, .. } => markdown,
            Self::Speech { text, .. } | Self::Conversation { text, .. } => text,
            Self::Code(code) => &code.text,
            Self::Reasoning(reasoning) => &reasoning.text,
            Self::Error(error) => &error.message,
            Self::Notice { message, .. } => message,
            Self::Tool(tool) => {
                let output = tool.output.value()?;
                return Some(
                    output
                        .as_str()
                        .map_or_else(|| output.to_string().into(), Into::into),
                );
            }
            Self::Silence { .. } | Self::Attachment { .. } => return None,
        };
        Some(text.into())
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
