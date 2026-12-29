//! OpenAI Responses and the Codex HTTP dialect.
use super::{replay::Thought, *};
use vis_codec::etag::json_sha256;

fn version(model: &str) -> (u64, u64) {
    let name = model
        .rsplit('/')
        .next()
        .unwrap_or(model)
        .to_ascii_lowercase();
    let Some(rest) = name.strip_prefix("gpt-") else {
        return (0, 0);
    };
    let digits = |s: &str| s.bytes().take_while(u8::is_ascii_digit).count();
    let n = digits(rest);
    let (major, tail) = rest.split_at_checked(n).unwrap_or((rest, ""));
    let major = major.parse().unwrap_or(0);
    if let Some(minor) = tail.strip_prefix('.') {
        let n = digits(minor);
        if matches!(minor.as_bytes().get(n), None | Some(b'-' | b'.')) {
            return (
                major,
                minor.get(..n).unwrap_or_default().parse().unwrap_or(0),
            );
        }
    } else if tail.is_empty() || tail.starts_with('-') {
        return (major, 0);
    }
    (0, 0)
}

/// Whether the model can take a cache mark on this part.
fn eligible(part: &Shown<'_>) -> bool {
    matches!(
        part.piece,
        Piece::Text(_) | Piece::Result(_) | Piece::Media(Content::Image { .. })
    )
}

/// The input of a request. The items are made only while they are written.
pub(super) struct Input<'a> {
    replay: Replay<'a>,
    /// The place of the message that went to `instructions`.
    rules: Option<usize>,
    facts: &'a ProviderFacts,
    /// The cache marks go out.
    explicit: bool,
    /// A message before calls has a mark of its own.
    comments: bool,
}

/// One item of the input. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum WireItem<'r, 'a> {
    Message {
        role: Role,
        content: Parts<'r, 'a>,
        #[serde(skip_serializing_if = "Option::is_none")]
        phase: Option<Phase>,
    },
    FunctionCall {
        call_id: &'r str,
        name: &'a str,
        arguments: JsonText<'a>,
        #[serde(skip_serializing_if = "Option::is_none")]
        id: Option<&'r str>,
    },
    FunctionCallOutput {
        call_id: &'r str,
        output: WireOutput<'a>,
    },
    #[serde(untagged)]
    Reasoning(Reasoning<'a>),
}

/// A reasoning item, as it came or made of a text without a signature.
#[derive(Serialize)]
#[serde(untagged)]
enum Reasoning<'a> {
    Signed(Value),
    Plain(ReasoningItem<'a>),
}

/// The parts of a message that are its content.
#[derive(Clone, Copy)]
struct Parts<'r, 'a> {
    parts: &'r [Shown<'a>],
    role: Role,
    explicit: bool,
}

/// The mark of an assistant message that only comments on its calls.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Phase {
    Commentary,
}

/// A reasoning item for a text without a signature.
#[derive(Serialize)]
#[serde(tag = "type", rename = "reasoning")]
struct ReasoningItem<'a> {
    summary: [Summary<'a>; 1],
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "summary_text")]
struct Summary<'a> {
    text: &'a str,
}

#[derive(Serialize)]
#[serde(untagged)]
enum WireOutput<'a> {
    Text(&'a str),
    Parts([WirePart<'a>; 1]),
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum WirePart<'a> {
    OutputText {
        text: &'a str,
    },
    InputText {
        text: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        prompt_cache_breakpoint: Option<Breakpoint>,
    },
    InputImage {
        image_url: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        detail: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        prompt_cache_breakpoint: Option<Breakpoint>,
    },
    InputAudio {
        audio_url: DataUrl<'a>,
    },
    InputFile {
        filename: &'a str,
        file_data: DataUrl<'a>,
    },
}

#[derive(Serialize)]
#[serde(tag = "mode", rename_all = "snake_case")]
enum Breakpoint {
    Explicit,
}

/// One item of the output. The model gets a reasoning item back as it came.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Item<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    phase: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "rows")]
    summary: Vec<Passage<'a>>,
    #[serde(borrow, deserialize_with = "rows")]
    content: Vec<Passage<'a>>,
    #[serde(borrow, deserialize_with = "text")]
    result: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    call_id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    arguments: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Passage<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    text: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    refusal: Option<Cow<'a, str>>,
}

impl Passage<'_> {
    fn is_refusal(&self) -> bool {
        self.kind == "refusal"
    }

    fn text(&self) -> &str {
        self.text.as_deref().unwrap_or_default()
    }
}

fn reasoning_item<'a>(thought: &Thought<'a>, stateless: bool) -> Option<Reasoning<'a>> {
    let signed = thought
        .signature
        .and_then(|sign| serde_json::from_str::<Value>(sign).ok())
        .filter(|item| view::<Item<'_>>(item).kind == "reasoning");
    let Some(mut item) = signed else {
        let summary = [Summary { text: thought.text }];
        let is_empty = thought.text.trim().is_empty();
        return (!is_empty).then_some(Reasoning::Plain(ReasoningItem { summary }));
    };
    let known: Item<'_> = view(&item);
    let is_bare = known.summary.is_empty() && known.content.is_empty();
    let id = match &known.id {
        Some(id) if !id.starts_with("rs_") => return None,
        Some(id) => Some(normal_id(id).into_owned()),
        None => None,
    };
    let fields = item.as_object_mut()?;
    if let Some(id) = id {
        fields.insert(Key::Id.wire().into(), id.into());
    }
    if stateless {
        fields.remove(Key::Id.wire());
        fields.remove(Key::EncryptedContent.wire());
        if is_bare {
            return None;
        }
    }
    Some(Reasoning::Signed(item))
}

impl<'a> Parts<'_, 'a> {
    fn iter(self) -> impl Iterator<Item = WirePart<'a>> {
        let is_reply = self.role == Role::Assistant;
        self.parts.iter().filter_map(move |part| {
            let prompt_cache_breakpoint = self.mark(part);
            match part.piece {
                Piece::Text(text) if is_reply => Some(WirePart::OutputText { text }),
                Piece::Text(text) => Some(WirePart::InputText {
                    text,
                    prompt_cache_breakpoint,
                }),
                Piece::Media(media) => media_part(media, prompt_cache_breakpoint),
                Piece::Call(_) | Piece::Result(_) | Piece::Thinking(_) | Piece::Refused => None,
            }
        })
    }

    fn mark(self, part: &Shown<'_>) -> Option<Breakpoint> {
        let is_marked = self.explicit && part.cache.is_some() && self.role != Role::Assistant;
        (is_marked && eligible(part)).then_some(Breakpoint::Explicit)
    }
}

impl Serialize for Parts<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

/// `None` when the host does not take this kind of media.
fn media_part(media: &Content, mark: Option<Breakpoint>) -> Option<WirePart<'_>> {
    Some(match media {
        Content::Image { url, detail } => WirePart::InputImage {
            image_url: url,
            detail: detail.as_deref(),
            prompt_cache_breakpoint: mark,
        },
        Content::Audio { media_type, data } => WirePart::InputAudio {
            audio_url: DataUrl { media_type, data },
        },
        Content::Document {
            name,
            media_type,
            data,
        } => WirePart::InputFile {
            filename: name,
            file_data: DataUrl { media_type, data },
        },
        Content::Video { .. }
        | Content::Text { .. }
        | Content::Thinking { .. }
        | Content::ToolCall(_)
        | Content::ToolResult { .. } => return None,
    })
}

impl<'a> Input<'a> {
    fn iter(&self) -> impl Iterator<Item = WireItem<'_, 'a>> {
        let turns = self.replay.turns().enumerate();
        let turns = turns.filter(|(at, _)| Some(*at) != self.rules);
        turns.flat_map(|(_, turn)| self.items(turn))
    }

    /// The items of one message: its thoughts, its content, its calls and its results.
    fn items<'r>(&'r self, turn: Turn<'r, 'a>) -> impl Iterator<Item = WireItem<'r, 'a>> {
        let role = match turn.role {
            Role::System => Role::Developer,
            role @ (Role::Developer | Role::User | Role::Assistant) => role,
        };
        let parts = Parts {
            parts: turn.parts,
            role,
            explicit: self.explicit,
        };
        let is_reply = role == Role::Assistant;
        let stateless = self.facts.stateless_items;
        let echoes = is_reply && !self.facts.disable_reasoning_echo;
        let thoughts = turn.parts.iter().filter(move |_| echoes);
        let thoughts = thoughts.filter_map(|part| part.piece.thought());
        let thoughts = thoughts.filter_map(move |thought| reasoning_item(thought, stateless));
        let calls = turn.parts.iter().filter_map(|part| part.piece.call());
        let calls = calls.map(move |call| {
            let (call_id, id) = match call.id.split_once('|') {
                Some((call_id, id)) => (call_id, Some(id)),
                None => (call.id.as_ref(), None),
            };
            WireItem::FunctionCall {
                call_id,
                name: call.name,
                arguments: JsonText(call.input),
                id: id.filter(|_| !stateless),
            }
        });
        let outputs = turn.parts.iter().filter_map(move |part| {
            let result = part.piece.result()?;
            let text = result.text;
            let marked = parts.mark(part).map(|mark| {
                WireOutput::Parts([WirePart::InputText {
                    text,
                    prompt_cache_breakpoint: Some(mark),
                }])
            });
            let id = result.id.as_ref();
            Some(WireItem::FunctionCallOutput {
                call_id: id.split_once('|').map_or(id, |(call, _)| call),
                output: marked.unwrap_or(WireOutput::Text(text)),
            })
        });
        let is_comment = is_reply && self.comments && calls.clone().next().is_some();
        let message = parts.iter().next().map(|_| WireItem::Message {
            role,
            content: parts,
            phase: is_comment.then_some(Phase::Commentary),
        });
        let thoughts = thoughts.map(WireItem::Reasoning);
        thoughts.chain(message).chain(calls).chain(outputs)
    }

    /// Whether the input has at least this many items.
    fn has(&self, count: usize) -> bool {
        count
            .checked_sub(1)
            .is_none_or(|last| self.iter().nth(last).is_some())
    }
}

impl Serialize for Input<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

pub(super) fn is_codex(facts: &ProviderFacts) -> bool {
    facts.codex
        || facts.provider == "openai-codex"
        || facts.base_url.contains("chatgpt.com/backend-api")
        || responses_path(facts).contains("/codex/responses")
}

fn responses_path(facts: &ProviderFacts) -> &str {
    facts.responses_path.as_deref().unwrap_or("/responses")
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let replay = Replay::of(
        &request.messages,
        &request.model,
        facts,
        ApiStyle::Responses,
    );
    let (mut http, body) = request_parts(request, facts, replay);
    http.body = json_bytes(&body);
    http
}

/// Mark the last part before the newest message that the next request keeps.
fn mark_prefix(replay: &mut Replay<'_>, aside: usize) {
    let mut seen = 0_usize;
    let parts = replay.last_mut(aside, |turn| {
        let is_input = turn.role != Role::Assistant && turn.parts.iter().any(eligible);
        seen = seen.saturating_add(usize::from(is_input));
        is_input && seen == 2
    });
    if let Some(part) = parts.and_then(|parts| parts.iter_mut().rev().find(|p| eligible(p))) {
        part.cache = Some(CacheTtl::FiveMinutes);
    }
}

fn request_parts<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
    mut replay: Replay<'a>,
) -> (HttpRequest, Fields<'a>) {
    let codex = is_codex(facts);
    let model_version = version(&request.model);
    let explicit = !codex && !facts.disable_explicit_cache && model_version >= (5, 6);
    if explicit {
        mark_prefix(&mut replay, request.aside);
    }
    let rules = (model_version < (6, 2))
        .then(|| replay.turns().position(|turn| turn.role == Role::System))
        .flatten();
    let instructions = rules
        .and_then(|at| replay.turns().nth(at))
        .map(|turn| lines(texts_of(turn.parts), "\n"))
        .filter(|text| !text.trim().is_empty());
    let mut body = Fields::default();
    body.set(Key::Model, request.model.as_str());
    let input = Input {
        replay,
        rules,
        facts,
        explicit,
        comments: (codex || facts.provider == "openai") && model_version >= (5, 3),
    };
    body.set(Key::Input, Field::Input(input));
    body.set_some(Key::Instructions, instructions);
    let stream = codex || stream_requested(request, facts);
    body.set_some(Key::Stream, stream.then_some(true));
    if codex {
        // What Vis asks of Codex. The options of the user can replace each field.
        body.set(Key::Store, false);
        body.set(
            Key::Include,
            Field::Include(["reasoning.encrypted_content"]),
        );
        body.set_in(Key::Reasoning, Key::Summary, "auto");
        body.set_in(Key::Text, Key::Verbosity, "low");
    }
    let key = cache_key::cache_key(request);
    // The ChatGPT backend keys cache affinity on `session-id`, not on `prompt_cache_key`.
    let mut defaults = Headers::new();
    if codex && let Some(key) = &key {
        defaults.insert(Header::SessionId, key.clone());
    }
    body.set_some(Key::PromptCache, key);
    body.merge(
        &facts.extra_body,
        &[
            Key::Tools,
            Key::ToolChoice,
            Key::MaxTokens,
            Key::MaxOutputTokens,
            Key::ReasoningEffort,
            Key::Verbosity,
            Key::ResponseFormat,
            Key::ProviderState,
            Key::StreamOptions,
            Key::Messages,
        ],
    );
    let extra = Extra::from(&facts.extra_body);
    if !codex {
        let limit = extra.output_limit().or(request.max_tokens);
        body.set_some(Key::MaxOutputTokens, limit);
    }
    let effort = extra.reasoning_effort;
    if let Some(effort) = effort.or(request.reasoning_effort.as_deref()) {
        body.set_in(Key::Reasoning, Key::Effort, effort);
    }
    text_options(&mut body, extra.verbosity, extra.response_format);
    if codex {
        body.set(Key::Stream, true);
    }
    let strip = codex || facts.strip_additional_properties;
    tools(request, &mut body, ApiStyle::Responses, strip);
    let path = responses_path(facts);
    (
        inference_post_bytes(request, facts, path, Vec::new(), stream, defaults),
        body,
    )
}

/// The `response_format` of Chat Completions. The Responses API has it in `text.format`.
fn text_format(chat: &Value) -> Option<Field<'_>> {
    let format = Fields::from(chat.as_object()?);
    match format.given(Key::Type)?.as_str()? {
        kind @ "json_schema" => {
            let mut fields = Fields::from(format.given(Key::JsonSchema)?.as_object()?);
            fields.set(Key::Type, kind);
            Some(Field::Fields(fields))
        }
        "json_object" | "text" => Some(chat.into()),
        _ => None,
    }
}

fn text_options<'a>(body: &mut Fields<'a>, verbosity: Option<&'a str>, chat: Option<&'a Value>) {
    let given = body.given(Key::Text).and_then(Value::as_object);
    let given = given.map(Fields::from).unwrap_or_default();
    let default = matches!(body.get(Key::Text), Some(Field::Fields(_))).then_some("low");
    let word = verbosity
        .or_else(|| given.given(Key::Verbosity)?.as_str())
        .or(default);
    let words = ["low", "medium", "high"];
    let verbosity = word.and_then(|word| words.into_iter().find(|w| w.eq_ignore_ascii_case(word)));
    if let Some(verbosity) = verbosity {
        body.set_in(Key::Text, Key::Verbosity, verbosity);
    }
    let is_set = given.given(Key::Format).is_some_and(Value::is_object);
    if !is_set && let Some(format) = chat.and_then(text_format) {
        body.set_in(Key::Text, Key::Format, format);
    }
}

/// The host gives each physical connection a new, session-local generation.
/// Keep this request and its cursor in memory only.
pub struct CodexSocketRequest<'a> {
    headers: Headers,
    input: SocketInput<'a>,
    stable: Fields<'a>,
    /// The digest of the stable fields.
    digest: [u8; 32],
    scope: SocketScope,
}

/// The user can give an input of their own.
enum SocketInput<'a> {
    Talk(Input<'a>),
    Given(&'a [Value]),
}

/// The input from an item on.
pub(super) struct Rest<'a> {
    input: &'a SocketInput<'a>,
    start: usize,
}

impl SocketInput<'_> {
    /// Whether the input has at least this many items.
    fn has(&self, count: usize) -> bool {
        match self {
            Self::Talk(input) => input.has(count),
            Self::Given(items) => items.len() >= count,
        }
    }
}

impl Serialize for Rest<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        match self.input {
            SocketInput::Talk(input) => out.collect_seq(input.iter().skip(self.start)),
            SocketInput::Given(items) => out.collect_seq(items.iter().skip(self.start)),
        }
    }
}

#[derive(Clone, PartialEq)]
struct SocketScope {
    url: String,
    account: String,
    session: String,
    generation: u64,
    disable_reasoning_echo: bool,
    input_override: bool,
}

pub struct CodexCursor {
    scope: SocketScope,
    /// The digest of the stable fields.
    stable: [u8; 32],
    response_id: String,
}

impl core::fmt::Debug for CodexSocketRequest<'_> {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("CodexSocketRequest")
            .finish_non_exhaustive()
    }
}

impl core::fmt::Debug for CodexCursor {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("CodexCursor").finish_non_exhaustive()
    }
}

impl<'a> CodexSocketRequest<'a> {
    pub fn new(
        request: &'a CanonicalRequest,
        facts: &'a ProviderFacts,
        generation: u64,
    ) -> Option<Self> {
        if !facts.codex && facts.provider != "openai-codex" {
            return None;
        }
        let style = ApiStyle::Responses;
        let replay = Replay::of(&request.messages, &request.model, facts, style);
        let parts = request_parts(request, facts, replay);
        Self::from_parts(request, facts, generation, parts)
    }

    /// The caller has verified the canonical prefix, including the last assistant.
    /// Normalize its calls together with the new results. Encoding the prefix
    /// alone would synthesize errors for every still outstanding call.
    pub fn resume(
        request: &'a CanonicalRequest,
        facts: &'a ProviderFacts,
        cursor: &CodexCursor,
        assistant: usize,
    ) -> Option<Self> {
        if facts.stateless_items
            || Key::Input.is_in(&facts.extra_body)
            || (!facts.codex && facts.provider != "openai-codex")
        {
            return None;
        }
        let tail = request.messages.get(assistant..)?;
        let (reply, new) = tail.split_first()?;
        if reply.role != Role::Assistant || reply.parts.is_empty() || new.is_empty() {
            return None;
        }
        let mut pending = HashSet::new();
        for part in &reply.parts {
            if let Content::ToolCall(call) = &part.content
                && !pending.insert(call.id.as_str())
            {
                return None;
            }
        }
        if new.iter().any(|message| message.role != Role::User) {
            return None;
        }
        for part in new.iter().flat_map(|message| &message.parts) {
            if let Content::ToolResult { id, .. } = &part.content
                && !pending.remove(id.as_str())
            {
                return None;
            }
            if matches!(part.content, Content::ToolCall(_)) {
                return None;
            }
        }
        if !pending.is_empty() {
            return None;
        }
        let mut replay = Replay::of(tail, &request.model, facts, ApiStyle::Responses);
        if replay.turns().next()?.role != Role::Assistant {
            return None;
        }
        // Earlier models require the instructions on every request.
        let mut rules = request.messages.iter();
        let rules = rules.find(|m| m.role == Role::System && !m.parts.is_empty());
        replay.replace_first(rules.filter(|_| version(&request.model) < (6, 2)));
        let form = Self::from_parts(
            request,
            facts,
            cursor.scope.generation,
            request_parts(request, facts, replay),
        )?;
        (form.scope == cursor.scope && form.digest == cursor.stable && form.input.has(1))
            .then_some(form)
    }

    fn from_parts(
        request: &'a CanonicalRequest,
        facts: &'a ProviderFacts,
        generation: u64,
        (http, mut stable): (HttpRequest, Fields<'a>),
    ) -> Option<Self> {
        let url = if let Some(tail) = http.url.strip_prefix("https://") {
            format!("wss://{tail}")
        } else {
            format!("ws://{}", http.url.strip_prefix("http://")?)
        };
        let mut headers = http.headers;
        for header in [Header::ContentType, Header::Accept, Header::AcceptEncoding] {
            headers.remove(header);
        }
        if !headers.has(Header::OpenaiBeta) {
            headers.insert(Header::OpenaiBeta, "responses_websockets=2026-02-06");
        }
        if !headers.has(Header::SessionId)
            && let Some(key) = cache_key::cache_key(request)
        {
            headers.insert(Header::SessionId, key);
        }
        let scope = SocketScope {
            url,
            account: headers.get(Header::ChatgptAccountId)?.to_owned(),
            session: headers.get(Header::SessionId)?.to_owned(),
            disable_reasoning_echo: facts.disable_reasoning_echo,
            input_override: Key::Input.is_in(&facts.extra_body),
            generation,
        };
        let input = stable.remove(Key::Input)?;
        let input = if let Some(given) = input.given() {
            SocketInput::Given(given.as_array()?)
        } else if let Field::Input(input) = input {
            SocketInput::Talk(input)
        } else {
            return None;
        };
        for key in [
            Key::PreviousResponseId,
            Key::MaxTokens,
            Key::MaxOutputTokens,
            Key::Stream,
        ] {
            stable.remove(key);
        }
        Some(Self {
            headers,
            input,
            digest: json_sha256(&stable),
            stable,
            scope,
        })
    }

    pub fn url(&self) -> &str {
        &self.scope.url
    }

    pub fn headers(&self) -> &Headers {
        &self.headers
    }

    /// `suffix_start` is the index of the first new item in the encoded input.
    /// The host supplies it only after it has verified the canonical history.
    /// A reset, changed request or new socket sends the full history instead.
    /// The host clears `turn_state` at the start of each human turn.
    pub fn frame(
        &self,
        continuation: Option<(&CodexCursor, usize)>,
        turn_state: Option<&str>,
        warmup: bool,
    ) -> Vec<u8> {
        let next = continuation.filter(|(cursor, start)| {
            !warmup
                && cursor.scope == self.scope
                && cursor.stable == self.digest
                && self.input.has(*start)
        });
        let mut body = self.stable.view();
        body.set(Key::Type, "response.create");
        body.set(Key::Stream, true);
        let id = next.map(|(cursor, _)| cursor.response_id.as_str());
        body.set_some(Key::PreviousResponseId, id);
        let rest = Rest {
            input: &self.input,
            start: next.map_or(0, |(_, start)| start),
        };
        body.set(Key::Input, Field::Rest(rest));
        if let Some(turn_state) = turn_state {
            body.set_in(Key::ClientMetadata, Key::CodexTurnState, turn_state);
        }
        if warmup {
            body.set(Key::Generate, false);
        }
        json_bytes(&body)
    }

    pub fn cursor(&self, result: &FinalResponse) -> Option<CodexCursor> {
        if result.continuation.terminal_kind != Some(TerminalKind::Finished) {
            return None;
        }
        Some(CodexCursor {
            scope: self.scope.clone(),
            stable: self.digest,
            response_id: result
                .continuation
                .response_id
                .as_deref()
                .filter(|s| !s.is_empty())?
                .into(),
        })
    }
}

/// Convert one complete WebSocket message into the existing Responses reducer input.
/// The reducer reads the JSON.
pub fn socket_event(frame: &[u8]) -> Result<Event<'_>, crate::ports::PortError> {
    if frame.len() > crate::sse::MAX_EVENT_BYTES {
        return Err(crate::ports::PortError::LimitExceeded);
    }
    let data = core::str::from_utf8(frame).map_err(|_| crate::ports::PortError::Transport)?;
    if !data.trim_start().starts_with('{') {
        return Err(crate::ports::PortError::Transport);
    }
    Ok(Event::Json { name: None, data })
}

pub fn cursor_rejected(failure: &StreamFailure) -> bool {
    let message = failure.message.to_ascii_lowercase();
    failure.code.as_ref().is_some_and(|code| {
        matches!(
            code.as_str().to_ascii_lowercase().as_str(),
            "previous_response_not_found" | "previous_response_id_not_found"
        )
    }) || (message.contains("not found")
        && (message.contains("previous_response") || message.contains("previous response")))
}

/// One stream event. `kind` says which of the other keys it has.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Frame<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "kind")]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    request_id: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "given")]
    headers: Option<Value>,
    #[serde(deserialize_with = "given")]
    turn_state: Option<Value>,
    #[serde(rename = "turn-state", deserialize_with = "given")]
    turn_state_header: Option<Value>,
    #[serde(borrow, deserialize_with = "text")]
    item_id: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    output_index: Option<u64>,
    #[serde(deserialize_with = "count")]
    content_index: Option<u64>,
    #[serde(deserialize_with = "count")]
    summary_index: Option<u64>,
    #[serde(borrow, deserialize_with = "text")]
    delta: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    text: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    part: Passage<'a>,
    #[serde(borrow, deserialize_with = "word")]
    arguments: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    refusal: Option<Cow<'a, str>>,
    item: Value,
    #[serde(borrow, deserialize_with = "object")]
    response: Reply<'a>,
    #[serde(borrow, deserialize_with = "maybe")]
    error: Option<Fault<'a>>,
}

/// The response in an event, or a whole reply without a stream.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reply<'a> {
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    status: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    error: Fault<'a>,
    #[serde(deserialize_with = "given")]
    output: Option<Value>,
    #[serde(deserialize_with = "maybe")]
    usage: Option<OpenAiUsage>,
    #[serde(deserialize_with = "maybe")]
    incomplete_details: Option<StopDetails>,
    #[serde(deserialize_with = "given")]
    headers: Option<Value>,
}

impl Frame<'_> {
    /// The routing token of the ChatGPT backend. The host sends it back in the same turn.
    fn turn_state(&self) -> Option<String> {
        [&self.headers, &self.response.headers]
            .into_iter()
            .flatten()
            .flat_map(|headers| headers.as_object().into_iter().flatten())
            .filter(|(key, _)| key.eq_ignore_ascii_case(Key::CodexTurnState.wire()))
            .map(|(_, value)| value)
            .chain(&self.turn_state)
            .chain(&self.turn_state_header)
            .find_map(scalar)
    }
}

/// A header value: a text or a number, or the first one of a list.
fn scalar(value: &Value) -> Option<String> {
    let value = value
        .as_array()
        .and_then(|values| values.first())
        .unwrap_or(value);
    match value {
        Value::Null | Value::Array(_) | Value::Object(_) => None,
        Value::String(s) => (!s.is_empty()).then(|| s.clone()),
        Value::Bool(_) | Value::Number(_) => Some(value.to_string()),
    }
}

#[derive(Debug, Default)]
pub struct Stream {
    output: Output,
    // Item index first, then its content index. Reasoning and tool items use content index zero.
    item_ids: BTreeMap<String, u64>,
    inferred: BTreeMap<&'static str, u64>,
    summary: BTreeMap<u64, SummaryPart>,
    commentary: std::collections::BTreeSet<u64>,
}

#[derive(Debug)]
struct SummaryPart {
    number: u64,
    start: usize,
    separate_item: bool,
}

fn index(item: u64, content: u64) -> u64 {
    (item.min(u64::from(u32::MAX)) << 32) | content.min(u64::from(u32::MAX))
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        Self {
            output: Output::new(&request.model, facts),
            ..Self::default()
        }
    }

    fn item_index(&mut self, frame: &Frame<'_>, kind: &str) -> u64 {
        if let Some(n) = frame
            .output_index
            .or_else(|| self.item_ids.get(frame.item_id.as_ref()).copied())
        {
            return n;
        }
        let family = if kind.starts_with("response.reasoning") {
            "reasoning"
        } else if kind.starts_with("response.output_text") {
            "message"
        } else {
            return 0;
        };
        if let Some(n) = self.inferred.get(family) {
            return *n;
        }
        // The map is finite, so the search always finds a free index.
        let n = (0..)
            .find(|n| !self.output.slots.contains_key(&index(*n, 0)))
            .unwrap_or_default();
        self.inferred.insert(family, n);
        n
    }

    fn summary(&mut self, n: u64, frame: &Frame<'_>, kind: &str, events: &mut Vec<StreamEvent>) {
        let i = index(n, 0);
        let added = kind == "response.reasoning_summary_part.added";
        let previous = self.summary.get(&n);
        let number = frame
            .summary_index
            .unwrap_or_else(|| previous.map_or(0, |p| p.number.saturating_add(u64::from(added))));
        if previous.is_some_and(|p| number < p.number) {
            return;
        }
        if previous.is_none_or(|p| number > p.number) {
            let separate_item =
                previous.map_or_else(|| self.has_prior_thinking(i), |p| p.separate_item);
            if previous.is_some() || separate_item {
                self.output.text(i, "\n\n", true, events);
            }
            self.summary.insert(
                n,
                SummaryPart {
                    number,
                    start: self.thinking_text(i).len(),
                    separate_item,
                },
            );
        }
        let suffix = if kind.ends_with(".delta") {
            &frame.delta
        } else {
            let full = frame.part.text.as_ref().unwrap_or(&frame.text);
            // Another item can take the slot after the summary starts. Then the start
            // is past the end of the slot text.
            let Some(current) = self
                .summary
                .get(&n)
                .and_then(|part| self.thinking_text(i).get(part.start..))
            else {
                return;
            };
            full.strip_prefix(current).unwrap_or_default()
        };
        self.output.text(i, suffix, true, events);
    }

    fn has_prior_thinking(&self, index: u64) -> bool {
        self.output.slots.range(..index).any(|(_, slot)| {
            matches!(slot.part.as_ref().map(|p| &p.content), Some(Content::Thinking { text, .. }) if !text.is_empty())
        })
    }

    fn thinking_text(&self, index: u64) -> &str {
        self.output
            .slots
            .get(&index)
            .and_then(|slot| slot.part.as_ref())
            .and_then(|p| match &p.content {
                Content::Thinking { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .unwrap_or_default()
    }

    // A commentary message can arrive as many deltas, a snapshot, or both.
    fn message_text(&mut self, i: u64, text: &str, snapshot: bool, events: &mut Vec<StreamEvent>) {
        if text.is_empty() {
            return;
        }
        let separate = self.commentary.contains(&i)
            && self
                .commentary
                .range(..i)
                .any(|prior| self.output.slots.contains_key(prior));
        if separate && (snapshot || !self.output.slots.contains_key(&i)) {
            self.output
                .fill_text(i, &format!("\n\n{text}"), false, events);
        } else if snapshot {
            self.output.fill_text(i, text, false, events);
        } else {
            self.output.text(i, text, false, events);
        }
    }

    fn item(&mut self, n: u64, raw: &Value, complete: bool, events: &mut Vec<StreamEvent>) {
        let i = index(n, 0);
        let item: Item<'_> = view(raw);
        let id = item.id.unwrap_or_default();
        if !id.is_empty() {
            self.item_ids.insert(id.to_string(), n);
        }
        match item.kind.as_ref() {
            "reasoning" if complete => {
                let text = self.reasoning_text(n, &item.summary, &item.content);
                self.output.fill_text(i, &text, true, events);
                self.output.signature(i, &raw.to_string(), false, false);
            }
            "message" => {
                if item.phase == "commentary" {
                    self.commentary.insert(i);
                }
                let content = item.content.into_iter().filter(|_| complete);
                for (part_index, part) in (0_u64..).zip(content) {
                    if part.is_refusal() {
                        self.output.data.continuation.stop_details = Some(StopDetails {
                            reason: part.refusal.map(Cow::into_owned),
                            ..StopDetails::default()
                        });
                    } else {
                        self.message_text(index(n, part_index), part.text(), true, events);
                    }
                }
            }
            "image_generation_call" if complete => self.output.image("", &item.result, events),
            "function_call" => {
                let id = match (item.call_id.as_ref(), id.as_ref()) {
                    (call, "") => call.to_owned(),
                    ("", id) => id.to_owned(),
                    (call, id) => format!("{call}|{id}"),
                };
                let had_tool = self.output.slots.get(&i).is_some_and(|s| s.tool.is_some());
                let args = if had_tool { "" } else { &item.arguments };
                self.output.tool(i, &id, &item.name, args, events);
                if complete {
                    self.output.complete_tool(i, Some(&item.arguments), events);
                }
            }
            _ => {}
        }
    }

    /// The whole text of a reasoning item: its summary, or its content when there is none.
    fn reasoning_text(&self, n: u64, summary: &[Passage<'_>], content: &[Passage<'_>]) -> String {
        let summary: Vec<_> = summary
            .iter()
            .map(Passage::text)
            .filter(|text| !text.is_empty())
            .collect();
        if summary.is_empty() {
            let texts: Vec<_> = content.iter().map(Passage::text).collect();
            return texts.join("\n");
        }
        let text = summary.join("\n\n");
        let separate = self.summary.get(&n).map_or_else(
            || self.has_prior_thinking(index(n, 0)),
            |part| part.separate_item,
        );
        if separate {
            format!("\n\n{text}")
        } else {
            text
        }
    }

    fn terminal_response(&mut self, kind: &str, reply: Reply<'_>, events: &mut Vec<StreamEvent>) {
        let facts = &mut self.output.data.continuation;
        if let Some(id) = reply.id {
            facts.response_id = Some(id.into_owned());
        }
        self.output.served_model(reply.model.as_deref());
        if kind == "response.failed" || reply.status == "failed" {
            self.output.failure(&reply.error, kind, events);
            return;
        }
        let incomplete = kind == "response.incomplete" || reply.status == "incomplete";
        let output = match reply.output {
            Some(Value::Array(items)) => items,
            _ => Vec::new(),
        };
        let mut refused = false;
        for (i, raw) in (0_u64..).zip(&output) {
            let item: Item<'_> = view(raw);
            let id = item.id.unwrap_or_default();
            let n = self
                .item_ids
                .get(id.as_ref())
                .copied()
                .or_else(|| self.inferred.remove(item.kind.as_ref()))
                .unwrap_or(i);
            // Calls that did not arrive whole settle with the finish reason.
            let is_whole = !incomplete || item.kind != "function_call";
            self.item(n, raw, is_whole, events);
            refused |= item.content.iter().any(Passage::is_refusal);
        }
        if let Some(usage) = reply.usage {
            self.output.usage(usage.into(), events);
        }
        let details = reply.incomplete_details;
        let reason = details
            .as_ref()
            .and_then(|details| details.reason.as_deref());
        let raw = if incomplete {
            reason.unwrap_or("incomplete")
        } else if refused {
            "refusal"
        } else if self.output.slots.values().any(|slot| {
            matches!(
                slot.part.as_ref().map(|p| &p.content),
                Some(Content::ToolCall(_))
            )
        }) {
            "tool_calls"
        } else {
            "completed"
        };
        self.output.finish(raw, events);
        if incomplete {
            self.output.data.continuation.stop_details = details;
        }
        self.output.terminal(
            if incomplete {
                TerminalKind::Incomplete
            } else {
                TerminalKind::Finished
            },
            kind,
        );
    }
}

impl StreamCodec for Stream {
    fn feed(&mut self, event: Event<'_>) -> Result<Vec<StreamEvent>, Error> {
        let mut events = Vec::new();
        let Event::Json { name, data } = event else {
            return Ok(events);
        };
        let frame: Frame<'_> = read(data).map_err(|_| Error::InvalidJson)?;
        if self.output.ended() {
            return Ok(events);
        }
        if self.output.data.continuation.turn_state.is_none() {
            self.output.data.continuation.turn_state = frame.turn_state();
        }
        let kind = frame.kind.as_deref().or(name).unwrap_or_default();
        self.output.event(kind, frame.request_id.as_deref());
        let n = self.item_index(&frame, kind);
        let i = index(n, frame.content_index.unwrap_or(0));
        match kind {
            "response.created" | "response.in_progress" => {
                self.output.data.continuation.response_id = frame.response.id.map(Cow::into_owned);
            }
            "response.output_item.added" | "response.output_item.done" => {
                self.item(n, &frame.item, kind.ends_with(".done"), &mut events);
                if kind.ends_with(".added") && events.is_empty() {
                    events.push(StreamEvent::Progress);
                }
            }
            "response.output_text.delta" => {
                self.message_text(i, &frame.delta, false, &mut events);
            }
            "response.output_text.done" => self.message_text(i, &frame.text, true, &mut events),
            "response.reasoning_summary_part.added"
            | "response.reasoning_summary_part.done"
            | "response.reasoning_summary_text.delta"
            | "response.reasoning_summary_text.done"
            | "response.reasoning_summary.delta"
            | "response.reasoning_summary.done" => self.summary(n, &frame, kind, &mut events),
            "response.reasoning_text.delta" | "response.reasoning.delta" => {
                self.output
                    .text(index(n, 0), &frame.delta, true, &mut events);
            }
            "response.reasoning_text.done" | "response.reasoning.done" => {
                self.output
                    .fill_text(index(n, 0), &frame.text, true, &mut events);
            }
            "response.function_call_arguments.delta" => {
                self.output
                    .tool(index(n, 0), "", "", &frame.delta, &mut events);
            }
            "response.function_call_arguments.done" => {
                // The complete item supplies the definitive ID, name and arguments.
                let slot = self.output.slots.get_mut(&index(n, 0));
                if let Some(tool) = slot.and_then(|slot| slot.tool.as_mut())
                    && let Some(args) = frame.arguments
                {
                    tool.arguments = args.into_owned();
                }
            }
            "response.refusal.delta" | "response.refusal.done" => {
                if let Some(text) = frame.refusal {
                    self.output.data.continuation.stop_details = Some(StopDetails {
                        reason: Some(text.into_owned()),
                        ..StopDetails::default()
                    });
                }
            }
            "response.completed" | "response.done" | "response.incomplete" | "response.failed" => {
                self.terminal_response(kind, frame.response, &mut events);
            }
            "error" => {
                // Some hosts put the fields of the error in the event itself.
                let fault = match frame.error {
                    Some(fault) => fault,
                    None => Fault {
                        kind: Some(kind.into()),
                        ..read(data).map_err(|_| Error::InvalidJson)?
                    },
                };
                self.output.failure(&fault, kind, &mut events);
            }
            "" => {
                // A reply without a stream is this one frame.
                let reply: Reply<'_> = read(data).map_err(|_| Error::InvalidJson)?;
                if reply.output.as_ref().is_some_and(Value::is_array) {
                    self.terminal_response("response.completed", reply, &mut events);
                }
            }
            _ => {}
        }
        Ok(events)
    }

    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        self.output.set_http_facts(status, headers);
    }

    fn eof(&mut self) -> Vec<StreamEvent> {
        self.output.eof()
    }
    fn response(&self) -> FinalResponse {
        self.output.response()
    }
    fn ended(&self) -> bool {
        self.output.ended()
    }
}

#[cfg(test)]
mod phase_tests {
    use super::Phase;

    #[test]
    fn the_wire_phase_stays_the_same() {
        assert_eq!(serde_json::json!(Phase::Commentary), "commentary");
    }
}
