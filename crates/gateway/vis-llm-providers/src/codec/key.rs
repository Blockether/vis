//! The names of the fields that Vis writes, reads or leaves out of a request body. Each API name
//! is here once. An option of the user can have any other name.
use super::Object;
use serde::{Serialize, Serializer};
use serde_json::Value;

macro_rules! keys {
    ($($(#[$note:meta])* $key:ident => $wire:literal,)*) => {
        #[derive(Clone, Copy, Debug, Eq, PartialEq)]
        pub(crate) enum Key {
            $($(#[$note])* $key,)*
        }

        impl Key {
            pub(crate) const fn wire(self) -> &'static str {
                match self {
                    $(Self::$key => $wire,)*
                }
            }

            fn read(name: &str) -> Option<Self> {
                match name {
                    $($wire => Some(Self::$key),)*
                    _ => None,
                }
            }
        }
    };
}

keys! {
    BlockBinding => "block_binding",
    CacheControl => "cache_control",
    ClientMetadata => "client_metadata",
    CodexTurnState => "x-codex-turn-state",
    Contents => "contents",
    ContextManagement => "context_management",
    Effort => "effort",
    EncryptedContent => "encrypted_content",
    Fallbacks => "fallbacks",
    Format => "format",
    GeminiMaxOutputTokens => "maxOutputTokens",
    Generate => "generate",
    GenerationConfig => "generationConfig",
    Id => "id",
    Include => "include",
    Input => "input",
    Instructions => "instructions",
    JsonSchema => "json_schema",
    /// Vis itself keeps to this limit. A provider refuses a field that it does not know.
    MaxContextTokens => "max_context_tokens",
    MaxCompletionTokens => "max_completion_tokens",
    MaxOutputTokens => "max_output_tokens",
    MaxTokens => "max_tokens",
    Messages => "messages",
    Model => "model",
    OutputConfig => "output_config",
    PreviousResponseId => "previous_response_id",
    PromptCacheKey => "prompt_cache_key",
    ProviderState => "provider-state",
    Reasoning => "reasoning",
    ReasoningEffort => "reasoning_effort",
    ResponseFormat => "response_format",
    ServiceTier => "service_tier",
    Store => "store",
    Stream => "stream",
    StreamOptions => "stream_options",
    Summary => "summary",
    System => "system",
    SystemInstruction => "systemInstruction",
    Temperature => "temperature",
    Text => "text",
    Thinking => "thinking",
    ThinkingConfig => "thinkingConfig",
    Thread => "thread",
    ToolChoice => "tool_choice",
    ToolConfig => "toolConfig",
    Tools => "tools",
    Type => "type",
    Verbosity => "verbosity",
}

impl Key {
    pub(crate) fn is(self, name: &str) -> bool {
        self.wire() == name
    }

    /// The value that the user set in `options`.
    pub(crate) fn of(self, options: &Object) -> Option<&Value> {
        options.get(self.wire())
    }

    pub(crate) fn is_in(self, options: &Object) -> bool {
        options.contains_key(self.wire())
    }
}

/// The name of a field in a body.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Name<'a> {
    Known(Key),
    /// Only the user sets this field.
    Other(&'a str),
}

impl Name<'_> {
    pub(super) fn is(self, key: Key) -> bool {
        self == Name::Known(key)
    }

    pub(super) fn is_one_of(self, keys: &[Key]) -> bool {
        matches!(self, Name::Known(key) if keys.contains(&key))
    }
}

impl From<Key> for Name<'_> {
    fn from(key: Key) -> Self {
        Self::Known(key)
    }
}

impl<'a> From<&'a str> for Name<'a> {
    fn from(name: &'a str) -> Self {
        Key::read(name).map_or(Self::Other(name), Self::Known)
    }
}

impl Serialize for Name<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.serialize_str(match self {
            Self::Known(key) => key.wire(),
            Self::Other(name) => name,
        })
    }
}
