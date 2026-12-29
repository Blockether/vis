//! What a server-side thread needs from a body: the messages as the next request compares
//! them, the identity of the fields that it keeps, and a body without what it already has.
use super::*;
use core::ops::RangeInclusive;
use vis_codec::etag::{Sha256Hex, json_sha256};

/// The longest history that a thread keeps, in bytes of JSON.
const MAX_HISTORY_BYTES: usize = 256 * 1024;

/// Headers that only a digest reads. They can have a key.
struct Digested<'a>(&'a Headers);

impl Serialize for Digested<'_> {
    fn serialize<S: serde::Serializer>(&self, to: S) -> Result<S::Ok, S::Error> {
        to.collect_map(self.0.iter())
    }
}

/// The messages that a request sent, as the next request compares them: each one as JSON,
/// with commas between them. A thread keeps only a small history, so the text ends soon after
/// the limit.
#[derive(Clone, Default)]
pub struct Past {
    text: Vec<u8>,
    ends: Vec<usize>,
    count: usize,
}

impl core::fmt::Debug for Past {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("Past").finish_non_exhaustive()
    }
}

impl Past {
    fn push(&mut self, message: WireMessage<'_, '_>) {
        self.count = self.count.saturating_add(1);
        if !self.is_small() {
            return;
        }
        if !self.ends.is_empty() {
            self.text.push(b',');
        }
        write_json(&mut self.text, &message.comparable());
        self.ends.push(self.text.len());
    }

    pub fn len(&self) -> usize {
        self.count
    }

    pub fn is_empty(&self) -> bool {
        self.count == 0
    }

    /// Whether these messages start with the ones of a small history.
    pub fn starts_with(&self, start: &Self) -> bool {
        self.ends.starts_with(&start.ends) && self.text.starts_with(&start.text)
    }

    /// Whether a thread can keep this history. The commas do not count.
    pub fn is_small(&self) -> bool {
        let commas = self.ends.len().saturating_sub(1);
        self.text.len().saturating_sub(commas) <= MAX_HISTORY_BYTES
    }

    /// The digest of the first `count` messages as a JSON list.
    pub fn digest(&self, count: usize) -> Option<String> {
        let end = count.checked_sub(1).map(|last| self.ends.get(last));
        let head = self
            .text
            .get(..end.map_or(Some(0), Option::<&usize>::copied)?)?;
        if head.len().saturating_add(2) > MAX_HISTORY_BYTES {
            return None;
        }
        let mut hash = Sha256Hex::default();
        for part in [b"[", head, b"]"] {
            hash.update(part);
        }
        Some(hash.finish())
    }

    /// Add the accepted reply. False when nothing of it goes out again.
    pub fn push_reply(&mut self, parts: &[Part], model: &str) -> bool {
        let role = Role::Assistant;
        let parts = parts
            .iter()
            .map(|part| Shown::of(part, role, ApiStyle::Messages, ""));
        let parts: Vec<_> = parts.collect();
        let turn = Turn {
            role,
            parts: &parts,
        };
        let message = WireMessage::of(turn, preserves_thinking("anthropic", model));
        message.map(|message| self.push(message)).is_some()
    }
}

impl WireMessage<'_, '_> {
    /// A cache mark is a wire hint, and a lone text has one form.
    fn comparable(self) -> Self {
        let without = Without {
            marks: true,
            ..self.blocks.without
        };
        let blocks = Blocks {
            without,
            ..self.blocks
        };
        Self {
            blocks,
            text: blocks.lone_text(),
            ..self
        }
    }
}

/// The `thread` field of a request.
#[derive(Clone, Copy, Debug, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum Link<'a> {
    Create,
    Continue { previous_message_id: &'a str },
}

/// How a request in a thread differs from the full one.
#[derive(Debug, Default)]
pub struct Change<'r> {
    pub link: Option<Link<'r>>,
    /// The messages that lose their cache marks, from the start.
    pub unmarked: usize,
    /// The messages that lose their thinking, from the start.
    pub thoughtless: usize,
    /// The places of the messages that do not go out.
    pub dropped: Vec<RangeInclusive<usize>>,
}

/// The fields that must stay as they are in a thread. The digest depends on their order.
#[derive(Serialize)]
struct Kept<'r, 'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    model: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    system: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tools: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_choice: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    thinking: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_management: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    output_config: Option<&'r Field<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cache_control: Option<&'r Field<'a>>,
}

/// The fields of a changed body, one after the other.
struct Changed<'r, 'a> {
    body: &'r Fields<'a>,
    /// The thread has the rules, the tools and this many messages.
    known: Option<usize>,
    change: &'r Change<'r>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum ChangedField<'r, 'a> {
    Same(&'r Field<'a>),
    Messages(ChangedMessages<'r, 'a>),
    Thread(Link<'r>),
}

struct ChangedMessages<'r, 'a> {
    messages: &'r Conversation<'a>,
    known: usize,
    change: &'r Change<'r>,
}

impl Serialize for ChangedMessages<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let change = self.change;
        let rows = self.messages.iter().enumerate().skip(self.known);
        let rows = rows.filter(|(at, _)| !change.dropped.iter().any(|places| places.contains(at)));
        out.collect_seq(rows.map(|(at, mut message)| {
            message.blocks.without = Without {
                marks: at < change.unmarked,
                thinking: at < change.thoughtless,
            };
            message
        }))
    }
}

impl Serialize for Changed<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let known = self.known;
        let fields = self
            .body
            .iter()
            .filter(|(name, _)| known.is_none() || !name.is_one_of(&[Key::System, Key::Tools]));
        let fields = fields.map(|(name, field)| {
            let field = match field {
                Field::Messages(messages) => ChangedField::Messages(ChangedMessages {
                    messages,
                    known: known.unwrap_or_default(),
                    change: self.change,
                }),
                same => ChangedField::Same(same),
            };
            (name, field)
        });
        let link = self.change.link.map(ChangedField::Thread);
        out.collect_map(fields.chain(link.map(|link| (Name::from(Key::Thread), link))))
    }
}

/// What Vis reads of the `thinking` of the user, for the binding of the blocks.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Bound<'a> {
    #[serde(borrow, deserialize_with = "object")]
    block_binding: Mismatch<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Mismatch<'a> {
    #[serde(borrow, deserialize_with = "text")]
    prefix_mismatch_behavior: Cow<'a, str>,
}

/// Whether a request with these options goes out in full, without a thread. Only such a
/// request can be sent again to refresh its prefix.
pub fn bypasses_threads(options: &Map<String, Value>) -> bool {
    Key::Thread.of(options).is_some_and(Value::is_null) || Key::Fallbacks.is_in(options)
}

impl Body<'_> {
    /// The messages of Vis. Without them, for example when the user set their own, there is
    /// no thread.
    pub fn past(&self) -> Option<Past> {
        let Some(Field::Messages(messages)) = self.0.get(Key::Messages) else {
            return None;
        };
        let mut past = Past::default();
        for message in messages.iter() {
            past.push(message);
        }
        Some(past)
    }

    /// Whether this request goes out in full. The `thread` option of the user goes away.
    pub fn take_bypass(&mut self) -> bool {
        let thread = self.0.remove(Key::Thread);
        matches!(thread, Some(Field::Given(Value::Null))) || self.0.has(Key::Fallbacks)
    }

    /// The model that the request names.
    pub fn model(&self) -> Option<&str> {
        match self.0.get(Key::Model) {
            Some(Field::Text(model)) => Some(model),
            Some(Field::Given(model)) => model.as_str(),
            _ => None,
        }
    }

    /// The provider itself removes a thinking block that no longer matches.
    pub fn drops_stale_thinking(&self) -> bool {
        if !preserves_thinking("anthropic", self.model().unwrap_or_default()) {
            return false;
        }
        match self.0.get(Key::Thinking) {
            Some(Field::Thinking(Thinking::Adaptive { block_binding, .. })) => {
                block_binding.is_some()
            }
            Some(Field::Given(thinking)) => {
                let bound: Bound<'_> = view(*thinking);
                bound.block_binding.prefix_mismatch_behavior == "drop_block"
            }
            Some(Field::Fields(thinking)) => match thinking.get(Key::BlockBinding) {
                Some(Field::Binding(BlockBinding::DropBlock)) => true,
                Some(Field::Given(binding)) => {
                    view::<Mismatch<'_>>(*binding).prefix_mismatch_behavior == "drop_block"
                }
                _ => false,
            },
            _ => false,
        }
    }

    /// The digest of the rules and the tools.
    pub fn standing(&self) -> [u8; 32] {
        json_sha256(&[self.0.get(Key::System), self.0.get(Key::Tools)])
    }

    /// The digest of the URL, the headers and the fields that a thread keeps. The headers can
    /// have a key, so only the digest stays.
    pub fn identity(&self, wire: &HttpRequest) -> [u8; 32] {
        let field = |key| self.0.get(key);
        let kept = Kept {
            model: field(Key::Model),
            system: field(Key::System),
            tools: field(Key::Tools),
            tool_choice: field(Key::ToolChoice),
            thinking: field(Key::Thinking),
            context_management: field(Key::ContextManagement),
            output_config: field(Key::OutputConfig),
            cache_control: field(Key::CacheControl),
        };
        json_sha256(&(&wire.url, Digested(&wire.headers), kept))
    }

    /// The full body with this change.
    pub fn encode_changed(&self, change: &Change<'_>) -> Vec<u8> {
        json_bytes(&Changed {
            body: &self.0,
            known: None,
            change,
        })
    }

    /// The body after `known` messages that the thread `id` has. It has the rules and the
    /// tools too.
    pub fn encode_next(&self, known: usize, id: &str) -> Vec<u8> {
        let link = Link::Continue {
            previous_message_id: id,
        };
        json_bytes(&Changed {
            body: &self.0,
            known: Some(known),
            change: &Change {
                link: Some(link),
                ..Change::default()
            },
        })
    }
}
