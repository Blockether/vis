//! The messages of a request as a provider gets them back. Everything borrows the request:
//! a turn sends its whole history again at each step.
use super::*;
use core::ops::Range;

/// One part of a message. Only the ids can differ from the history.
#[derive(Clone)]
pub(super) enum Piece<'a> {
    Text(&'a str),
    Call(Call<'a>),
    Result(Answer<'a>),
    Thinking(Thought<'a>),
    /// An image, a recording or a document that the host takes.
    Media(&'a Content),
    /// One that it does not take.
    Refused,
}

#[derive(Clone)]
pub(super) struct Call<'a> {
    pub id: Cow<'a, str>,
    pub name: &'a str,
    pub input: &'a Value,
}

#[derive(Clone)]
pub(super) struct Answer<'a> {
    pub id: Cow<'a, str>,
    pub text: &'a str,
    pub is_error: bool,
}

#[derive(Clone, Copy)]
pub(super) struct Thought<'a> {
    pub text: &'a str,
    pub signature: Option<&'a str>,
    pub redacted: bool,
}

#[derive(Clone)]
pub(super) struct Shown<'a> {
    pub piece: Piece<'a>,
    pub cache: Option<CacheTtl>,
}

impl<'a> Piece<'a> {
    pub(super) fn text(&self) -> Option<&'a str> {
        let Self::Text(text) = self else { return None };
        Some(text)
    }

    pub(super) fn call(&self) -> Option<&Call<'a>> {
        let Self::Call(call) = self else { return None };
        Some(call)
    }

    pub(super) fn result(&self) -> Option<&Answer<'a>> {
        let Self::Result(result) = self else {
            return None;
        };
        Some(result)
    }

    pub(super) fn thought(&self) -> Option<&Thought<'a>> {
        let Self::Thinking(thought) = self else {
            return None;
        };
        Some(thought)
    }
}

impl<'a> Shown<'a> {
    /// The part for this host. The check reads all the data, so it runs once.
    pub(super) fn of(part: &'a Part, role: Role, style: ApiStyle, provider: &str) -> Self {
        let mut shown = Self::from(part);
        if let Piece::Media(media) = shown.piece
            && !accepts_provider_input(style, provider, role, media)
        {
            shown.piece = Piece::Refused;
        }
        shown
    }
}

impl<'a> From<&'a Part> for Shown<'a> {
    fn from(part: &'a Part) -> Self {
        let piece = match &part.content {
            Content::Text { text } => Piece::Text(text),
            Content::ToolCall(call) => Piece::Call(Call {
                id: Cow::Borrowed(&call.id),
                name: &call.name,
                input: &call.input,
            }),
            Content::ToolResult { id, text, is_error } => Piece::Result(Answer {
                id: Cow::Borrowed(id),
                text,
                is_error: *is_error,
            }),
            Content::Thinking {
                text,
                signature,
                redacted,
            } => Piece::Thinking(Thought {
                text,
                signature: signature.as_deref(),
                redacted: *redacted,
            }),
            media @ (Content::Image { .. }
            | Content::Audio { .. }
            | Content::Video { .. }
            | Content::Document { .. }) => Piece::Media(media),
        };
        Self {
            piece,
            cache: part.cache,
        }
    }
}

/// The parts of all messages in one list, so that a long history needs no list for each.
#[derive(Default)]
pub(super) struct Replay<'a> {
    parts: Vec<Shown<'a>>,
    rows: Vec<Row>,
}

struct Row {
    role: Role,
    parts: Range<usize>,
}

/// One message with its parts.
#[derive(Clone, Copy)]
pub(super) struct Turn<'r, 'a> {
    pub role: Role,
    pub parts: &'r [Shown<'a>],
}

const NO_RESULT: &str = "No result: the tool call did not complete (failed or interrupted).";

/// A reply that ended early has no use for the model.
fn is_cut(message: &Message) -> bool {
    message.role == Role::Assistant
        && match &message.finish {
            Some(
                FinishReason::Incomplete | FinishReason::Refusal | FinishReason::ContentFilter,
            ) => true,
            Some(FinishReason::Other(reason)) => {
                matches!(reason.as_str(), "aborted" | "error" | "interrupted")
            }
            Some(FinishReason::Stop | FinishReason::ToolCalls | FinishReason::MaxTokens) | None => {
                false
            }
        }
}

impl<'a> Replay<'a> {
    fn with_capacity(messages: &[Message]) -> Self {
        Self {
            parts: Vec::with_capacity(messages.iter().map(|m| m.parts.len()).sum()),
            rows: Vec::with_capacity(messages.len()),
        }
    }

    /// End a message with the parts that came after the one before it.
    fn close(&mut self, role: Role) {
        let start = self.rows.last().map_or(0, |row| row.parts.end);
        let parts = start..self.parts.len();
        self.rows.push(Row { role, parts });
    }

    /// The messages as they are, for a history whose ids and results are known to fit.
    pub(super) fn settled(messages: &'a [Message]) -> Self {
        let mut replay = Self::with_capacity(messages);
        for message in messages {
            replay.parts.extend(message.parts.iter().map(Shown::from));
            replay.close(message.role);
        }
        replay
    }

    pub(super) fn of(
        messages: &'a [Message],
        model: &str,
        facts: &ProviderFacts,
        style: ApiStyle,
    ) -> Self {
        let mut draft = Self::with_capacity(messages);
        let ids = draft.read(messages, model, facts, style);
        // Gemini takes a call without a result.
        draft.paired(&ids, style != ApiStyle::Gemini)
    }

    /// Take the parts that this provider can read, and give the calls their wire ids. Return
    /// these ids.
    fn read(
        &mut self,
        messages: &'a [Message],
        model: &str,
        facts: &ProviderFacts,
        style: ApiStyle,
    ) -> HashMap<&'a str, Cow<'a, str>> {
        let parts = messages.iter().flat_map(|m| m.parts.iter());
        let calls = parts.filter(|part| part.content.call().is_some()).count();
        let mut ids = HashMap::with_capacity(calls);
        let host = if style == ApiStyle::Responses && responses::is_codex(facts) {
            "openai-codex"
        } else {
            &facts.provider
        };
        for message in messages.iter().filter(|message| !is_cut(message)) {
            let is_foreign = message
                .origin
                .as_ref()
                .is_some_and(|o| o.provider != facts.provider || o.model != model);
            let is_foreign_reply = is_foreign && message.role == Role::Assistant;
            for part in message.parts.iter() {
                let mut part = Shown::of(part, message.role, style, host);
                match &mut part.piece {
                    Piece::Thinking(_) if is_foreign_reply => continue,
                    Piece::Call(call) => {
                        if let Cow::Borrowed(id) = call.id {
                            let target = if is_foreign && style == ApiStyle::Responses {
                                id.split_once('|').map_or(id, |(call, _)| call)
                            } else {
                                id
                            };
                            call.id = wire_id(target, style);
                            ids.insert(id, call.id.clone());
                        }
                    }
                    Piece::Text(_)
                    | Piece::Result(_)
                    | Piece::Thinking(_)
                    | Piece::Media(_)
                    | Piece::Refused => {}
                }
                self.parts.push(part);
            }
            self.close(message.role);
        }
        ids
    }

    /// Give each result the id of its call. With `needs_results`, each call of a reply gets a
    /// result.
    fn paired(self, ids: &HashMap<&'a str, Cow<'a, str>>, needs_results: bool) -> Self {
        let results = self.parts.iter().filter_map(|part| part.piece.result());
        let results = results.filter_map(|result| ids.get(result.id.as_ref()));
        let mut answered = HashSet::with_capacity(ids.len());
        answered.extend(results);
        let mut out = Self {
            parts: Vec::with_capacity(self.parts.len()),
            rows: Vec::with_capacity(self.rows.len()),
        };
        let mut parts = self.parts.into_iter();
        let mut missing = Vec::new();
        for Row { role, parts: range } in self.rows {
            let start = out.parts.len();
            let mut has_result = false;
            for mut part in parts.by_ref().take(range.len()) {
                if let Piece::Result(result) = &mut part.piece {
                    // Replay may have dropped the assistant message that owned this result.
                    let Some(id) = ids.get(result.id.as_ref()) else {
                        continue;
                    };
                    result.id.clone_from(id);
                    has_result = true;
                }
                out.parts.push(part);
            }
            if has_result && role == Role::User {
                out.parts.append(&mut missing);
            } else if !missing.is_empty() {
                let end = out.parts.len();
                out.parts.splice(start..start, missing.drain(..));
                let added = out.parts.len().saturating_sub(end);
                let parts = start..start.saturating_add(added);
                let role = Role::User;
                out.rows.push(Row { role, parts });
            }
            let start = out.rows.last().map_or(0, |row| row.parts.end);
            if out.parts.len() == start {
                continue;
            }
            out.close(role);
            if needs_results && role == Role::Assistant {
                let new = out.parts.get(start..).unwrap_or_default();
                let calls = new.iter().filter_map(|part| part.piece.call());
                let calls = calls.filter(|call| !answered.contains(&call.id));
                missing.extend(calls.map(|call| no_result(&call.id)));
            }
        }
        if !missing.is_empty() {
            out.parts.append(&mut missing);
            out.close(Role::User);
        }
        out
    }

    /// Put a message of the history in the place of the first one, or remove that one.
    pub(super) fn replace_first(&mut self, new: Option<&'a Message>) {
        let Some(first) = self.rows.first_mut() else {
            return;
        };
        let Some(new) = new else {
            self.rows.remove(0);
            return;
        };
        let start = self.parts.len();
        self.parts.extend(new.parts.iter().map(Shown::from));
        *first = Row {
            role: new.role,
            parts: start..self.parts.len(),
        };
    }

    pub(super) fn turns(&self) -> impl DoubleEndedIterator<Item = Turn<'_, 'a>> + Clone {
        self.rows.iter().map(|row| Turn {
            role: row.role,
            parts: self.parts.get(row.parts.clone()).unwrap_or_default(),
        })
    }

    pub(super) fn parts(&self) -> &[Shown<'a>] {
        &self.parts
    }

    /// The parts of the message that `is_wanted` finds first from the end.
    pub(super) fn last_mut(
        &mut self,
        skip: usize,
        mut is_wanted: impl FnMut(Turn<'_, 'a>) -> bool,
    ) -> Option<&mut [Shown<'a>]> {
        let row = self.rows.iter().rev().skip(skip).find(|row| {
            let parts = self.parts.get(row.parts.clone()).unwrap_or_default();
            let role = row.role;
            is_wanted(Turn { role, parts })
        })?;
        self.parts.get_mut(row.parts.clone())
    }
}

fn no_result<'a>(id: &Cow<'a, str>) -> Shown<'a> {
    Shown {
        piece: Piece::Result(Answer {
            id: id.clone(),
            text: NO_RESULT,
            is_error: true,
        }),
        cache: None,
    }
}

pub(super) fn normal_id(id: &str) -> Cow<'_, str> {
    let is_plain = |byte: u8| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_');
    if id.len() <= 64 && id.bytes().all(is_plain) {
        let clean = id.trim_end_matches('_');
        return Cow::Borrowed(if clean.is_empty() { id } else { clean });
    }
    let mut clean: String = id
        .chars()
        .map(|c| match u8::try_from(c) {
            Ok(byte) if is_plain(byte) => c,
            _ => '_',
        })
        .collect();
    if clean.len() > 64 {
        clean.truncate(53);
        let clean = clean.trim_end_matches('_');
        return Cow::Owned(format!("{clean}_{}", short_hash(id)));
    }
    let end = clean.trim_end_matches('_').len();
    if end == 0 {
        return Cow::Borrowed(id);
    }
    clean.truncate(end);
    Cow::Owned(clean)
}

/// Ten digits of base 36. Saved talks have ids with this hash, so it must not change.
fn short_hash(id: &str) -> String {
    // Hash the UTF-16 string with the 31-multiplier string hash, then apply Murmur3.
    let hash = id
        .encode_utf16()
        .fold(0_u32, |h, c| h.wrapping_mul(31).wrapping_add(c.into()));
    let mix = hash
        .wrapping_mul(0xcc9e2d51)
        .rotate_left(15)
        .wrapping_mul(0x1b873593);
    let mut h = (if hash == 0 {
        0
    } else {
        mix.rotate_left(13).wrapping_mul(5).wrapping_add(0xe6546b64)
    }) ^ 4;
    if hash == 0 {
        h = 0;
    }
    h = (h ^ (h >> 16)).wrapping_mul(0x85ebca6b);
    h = (h ^ (h >> 13)).wrapping_mul(0xc2b2ae35);
    h ^= h >> 16;
    let mut digits = Vec::new();
    loop {
        digits.push(char::from_digit(h % 36, 36).unwrap_or('0'));
        h /= 36;
        if h == 0 {
            break;
        }
    }
    let padded = digits.into_iter().rev().chain(core::iter::repeat('0'));
    padded.take(10).collect()
}

pub(super) fn wire_id(id: &str, style: ApiStyle) -> Cow<'_, str> {
    if style != ApiStyle::Responses {
        return normal_id(id);
    }
    let Some((call, item)) = id.split_once('|') else {
        return normal_id(id);
    };
    let name = if item.starts_with("fc_") {
        Cow::Borrowed(item)
    } else {
        Cow::Owned(format!("fc_{item}"))
    };
    let (wire_call, wire_name) = (normal_id(call), normal_id(&name));
    if wire_call == call && wire_name == item {
        return Cow::Borrowed(id);
    }
    Cow::Owned(format!("{wire_call}|{wire_name}"))
}
