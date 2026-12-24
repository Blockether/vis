//! The blocks of a reply. `vis-gen` writes the types from `contract/schema/content.json`.

include!("content_gen.rs");

use serde::{Deserialize, Deserializer};

/// Reads the content of a stored turn. A block of another shape is left out.
///
/// # Errors
/// The content is not JSON.
pub fn stored<'de, D: Deserializer<'de>>(content: D) -> Result<Vec<Block>, D::Error> {
    let content = serde_json::Value::deserialize(content)?;
    Ok(Block::read_all(content).unwrap_or_default())
}

/// The text of an answer for search, alerts and run receipts.
#[must_use]
pub fn text(blocks: &[Block]) -> String {
    let parts: Vec<_> = blocks.iter().filter_map(Block::text).collect();
    parts.join("\n\n")
}

impl Block {
    /// Read the blocks of a stored reply. `None` for a turn that stored no reply. A block of
    /// another shape goes away, never the reply.
    #[must_use]
    pub fn read_all(content: serde_json::Value) -> Option<Vec<Self>> {
        let serde_json::Value::Array(blocks) = content else {
            return None;
        };
        Some(blocks.into_iter().filter_map(Self::read).collect())
    }

    /// Read a block that an older gateway stored. Such a block can have no id.
    #[must_use]
    pub fn read(mut block: serde_json::Value) -> Option<Self> {
        let fields = block.as_object_mut()?;
        fields.entry("id").or_insert_with(|| "".into());
        Self::deserialize(block).ok()
    }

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

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_stored_answer_without_an_id_is_read() {
        let content = json!([{"type":"prose","markdown":"The answer."},{"type":"later"},7]);
        let blocks = stored(content).unwrap();
        assert_eq!(blocks.len(), 1);
        assert_eq!(blocks[0].prose(), Some("The answer."));
        assert!(stored(json!("text")).unwrap().is_empty());
    }
}
