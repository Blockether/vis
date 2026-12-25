//! An Anthropic thread is an optional cache of canonical session history.
use super::*;
use serde::{Deserialize, Serialize};
use serde_json::{Map, json};
use std::borrow::Cow;
use vis_codec::etag::sha256_hex;
use vis_contract::foreign;
use vis_llm_providers::ports::HttpRequest;

/// Saved thread cursors: a cache of session history, not a store.
/// The host removes a saved cursor before returning it. A failure is a cache miss.
pub trait ThreadCursors: Send + Sync {
    fn accepts(&self, _session: &str) -> bool {
        true
    }
    fn take(&self, session: &str) -> Option<ThreadCursor>;
    fn put(&self, session: &str, cursor: &ThreadCursor);
}

/// A saved cursor. It has digests of the request, never its text or its headers.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ThreadCursor {
    pub version: u8,
    pub at: i64,
    /// The digest of the URL, the headers and the fields that a thread keeps.
    pub identity: String,
    /// How many messages the thread has, and their digest.
    pub count: usize,
    pub history: String,
    /// The digest of the system prompt and the tools.
    pub standing: String,
    /// The last message of the thread.
    pub id: String,
    pub replayed: bool,
    pub paused: bool,
}

const BETA: &str = "message-threads-2026-08-12";
const TTL: u64 = 300_000;
/// The form of a saved cursor.
const VERSION: u8 = 1;
const MAX_SESSIONS: usize = 32;
const MAX_HISTORY_BYTES: usize = 256 * 1024;

#[derive(Default)]
pub(super) struct Pool {
    /// A request takes the state of its session out and puts the next one in. The
    /// digests and the files between the two never stop another session.
    states: Lock<BTreeMap<String, State>>,
    durable: Option<(Arc<dyn ThreadCursors>, Arc<dyn ClockPort>)>,
}

struct State {
    touched: u64,
    identity: Identity,
    cursor: Option<Cursor>,
    disabled: bool,
    invalid_thinking: usize,
    refused: Vec<Refused>,
}

#[derive(PartialEq)]
struct Identity {
    url: String,
    headers: Headers,
    fields: Fields,
}

/// The fields that must stay as they are in a thread. The digest depends on their order.
#[derive(PartialEq, Serialize)]
struct Fields {
    #[serde(skip_serializing_if = "Option::is_none")]
    model: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    system: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tools: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_choice: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    thinking: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_management: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    output_config: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cache_control: Option<Value>,
}

/// The `thread` field of a request.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum Link<'a> {
    Create,
    Continue { previous_message_id: &'a str },
}

struct Cursor {
    id: String,
    history: Vec<Value>,
    replayed: bool,
    paused: bool,
}

struct Refused {
    prefix: Vec<Value>,
    start: usize,
}

pub(super) struct Plan {
    identity: Identity,
    body: Map<String, Value>,
    starting_history: Vec<Value>,
    invalid_thinking: usize,
    refuse_from: usize,
    refused: Vec<Refused>,
    invalid_input: bool,
    delta: Option<(usize, Cursor)>,
    disabled: bool,
    replayed: bool,
    bypass: bool,
}

#[derive(Clone, Copy, PartialEq)]
pub(super) enum Repair {
    Miss,
    Create,
    Disable,
}

impl Repair {
    pub(super) fn from_code(code: &str) -> Option<Self> {
        match code {
            "thread_not_found" => Some(Self::Miss),
            "thread_already_continued" | "thread_continue_in_flight" => Some(Self::Create),
            "thread_unsupported_request" => Some(Self::Disable),
            _ => None,
        }
    }
}

impl Pool {
    pub(super) fn persistent(store: Arc<dyn ThreadCursors>, clock: Arc<dyn ClockPort>) -> Self {
        Self {
            states: Lock::default(),
            durable: Some((store, clock)),
        }
    }

    pub(super) fn store(&self) -> Option<Arc<dyn ThreadCursors>> {
        self.durable.as_ref().map(|(store, _)| store.clone())
    }

    #[cfg(test)]
    fn plan(&self, session: &str, wire: &HttpRequest, now: u64) -> Option<Plan> {
        self.plan_body(session, wire, serde_json::from_slice(&wire.body).ok()?, now)
    }

    /// Whether a request with these fields goes out in full, without a thread. Only such a
    /// request can be sent again to refresh its prefix.
    pub(super) fn is_bypassed(body: &Map<String, Value>) -> bool {
        body.get("thread").is_some_and(Value::is_null) || body.contains_key("fallbacks")
    }

    pub(super) fn plan_body(
        &self,
        session: &str,
        wire: &HttpRequest,
        mut body: Map<String, Value>,
        now: u64,
    ) -> Option<Plan> {
        let bypass = Self::is_bypassed(&body);
        body.remove("thread");
        if bypass {
            self.states.lock().remove(session);
        }
        let starting_history: Vec<_> = body
            .get("messages")?
            .as_array()?
            .iter()
            .map(comparable)
            .collect();
        let identity = Identity {
            url: wire.url.clone(),
            headers: wire.headers.clone(),
            fields: Fields::of(&body),
        };
        let found = self.states.lock().remove(session);
        let previous_prefix_changed = found.as_ref().is_some_and(|s| {
            let (old, new) = (&s.identity.fields, &identity.fields);
            old.system != new.system || old.tools != new.tools
        });
        let invalid_thinking = if previous_prefix_changed {
            starting_history.len()
        } else {
            found.as_ref().map_or(0, |s| s.invalid_thinking)
        };
        let mut state = found
            .filter(|state| state.identity == identity && now.saturating_sub(state.touched) < TTL);
        let durable = self
            .durable
            .as_ref()
            .filter(|(store, _)| store.accepts(session));
        let saved = durable.and_then(|(store, clock)| {
            let row = store.take(session)?;
            let age = clock.wall_ms().checked_sub(row.at);
            let fresh = age.is_some_and(|age| u64::try_from(age).is_ok_and(|age| age < TTL));
            (!bypass && fresh && row.version == VERSION).then_some(row)
        });
        let invalid_thinking = if saved
            .as_ref()
            .is_some_and(|row| row.standing != identity.standing())
        {
            starting_history.len()
        } else {
            invalid_thinking
        };
        let disabled = bypass || state.as_ref().is_some_and(|s| s.disabled);
        let matching = saved.filter(|row| !disabled && row.identity == identity.digest());
        let cursor = if durable.is_some() {
            // No in-memory copy may bypass the durable consume operation.
            matching
                .as_ref()
                .and_then(|row| Cursor::restore(row, &starting_history))
        } else {
            state.as_mut().and_then(|state| state.cursor.take())
        };
        let invalid_input = !disabled
            && cursor.as_ref().map_or_else(
                || starting_history.is_empty() || matching.as_ref().is_some_and(|row| row.paused),
                |cursor| {
                    let matches = starting_history.starts_with(&cursor.history);
                    if cursor.paused {
                        !matches || starting_history.len() != cursor.history.len()
                    } else {
                        matches && starting_history.len() == cursor.history.len()
                    }
                },
            );
        if invalid_input {
            // Nothing was sent. A valid continuation can still consume this cursor.
            if let (Some((store, _)), Some(row)) = (durable, matching) {
                store.put(session, &row);
            }
            if let Some(mut state) = state {
                state.cursor = cursor;
                self.states.lock().insert(session.into(), state);
            }
            return Some(Plan {
                identity,
                body,
                starting_history,
                invalid_thinking,
                refuse_from: 0,
                refused: Vec::new(),
                invalid_input,
                delta: None,
                disabled,
                replayed: false,
                bypass,
            });
        }
        let refused = state.map_or_else(Vec::new, |s| s.refused);
        let delta = cursor.and_then(|cursor| {
            let count = cursor.history.len();
            (!disabled && starting_history.starts_with(&cursor.history)).then_some((count, cursor))
        });
        let refuse_from = delta.as_ref().map_or_else(
            || starting_history.len().saturating_sub(1),
            |(count, _)| *count,
        );
        Some(Plan {
            identity,
            body,
            starting_history,
            invalid_thinking,
            refuse_from,
            refused,
            invalid_input,
            delta,
            disabled,
            replayed: false,
            bypass,
        })
    }

    pub(super) fn accept(
        &self,
        session: &str,
        plan: Plan,
        reply: Option<&FinalResponse>,
        was_refused: bool,
        now: u64,
    ) {
        if plan.bypass {
            return;
        }
        let mut refused = plan.refused;
        let cursor = if was_refused {
            if small_history(&plan.starting_history) {
                if refused.len() == 2 {
                    refused.remove(0);
                }
                refused.push(Refused {
                    prefix: plan.starting_history,
                    start: plan.refuse_from,
                });
            }
            None
        } else if plan.disabled {
            None
        } else {
            reply.and_then(|reply| {
                let id = reply
                    .continuation
                    .response_id
                    .as_ref()
                    .filter(|id| !id.is_empty())?;
                let paused = reply.continuation.raw_finish_reason.as_deref() == Some("pause_turn");
                if !paused
                    && !matches!(
                        reply.finish,
                        Some(
                            FinishReason::Stop | FinishReason::ToolCalls | FinishReason::MaxTokens
                        )
                    )
                {
                    return None;
                }
                let model = plan.identity.fields.model();
                let mut answered = reply.route.iter().zip(model);
                if answered.any(|(route, model)| route.model != model) {
                    return None;
                }
                // Compare the caller's transcript, not the cleaned replay body.
                let mut history = plan.starting_history;
                if let Some(assistant) =
                    messages::assistant_wire(&reply.parts, model.unwrap_or_default())
                {
                    history.push(comparable(&assistant));
                } else if !paused {
                    return None;
                }
                small_history(&history).then(|| Cursor {
                    id: id.clone(),
                    history,
                    replayed: plan.replayed,
                    paused,
                })
            })
        };
        let state = State {
            touched: now,
            identity: plan.identity,
            cursor,
            disabled: plan.disabled,
            invalid_thinking: plan.invalid_thinking,
            refused,
        };
        if let Some((store, clock)) = &self.durable
            && store.accepts(session)
            && let Some(cursor) = &state.cursor
            && let Some(row) = cursor.snapshot(&state.identity, clock.wall_ms())
        {
            store.put(session, &row);
        }
        let mut states = self.states.lock();
        if states.len() >= MAX_SESSIONS
            && let Some(key) = states
                .iter()
                .min_by_key(|(_, s)| s.touched)
                .map(|(key, _)| key.clone())
        {
            states.remove(&key);
        }
        states.insert(session.into(), state);
    }
}

impl Fields {
    fn of(body: &Map<String, Value>) -> Self {
        let field = |key| body.get(key).cloned();
        Self {
            model: field("model"),
            system: field("system"),
            tools: field("tools"),
            tool_choice: field("tool_choice"),
            thinking: field("thinking"),
            context_management: field("context_management"),
            output_config: field("output_config"),
            cache_control: field("cache_control"),
        }
    }

    fn model(&self) -> Option<&str> {
        self.model.as_ref()?.as_str()
    }
}

impl Identity {
    fn standing(&self) -> String {
        let fields = json!([self.fields.system, self.fields.tools]).to_string();
        sha256_hex(fields.as_bytes())
    }

    fn digest(&self) -> String {
        // Fixed wire fields include all headers. Never save their original values.
        let bytes = json!([self.url, self.headers, self.fields]).to_string();
        sha256_hex(bytes.as_bytes())
    }
}

fn history_digest(history: &[Value]) -> Option<String> {
    let encoded = serde_json::to_string(history).ok()?;
    (encoded.len() <= MAX_HISTORY_BYTES).then(|| sha256_hex(encoded.as_bytes()))
}

impl Cursor {
    fn valid_id(id: &str) -> bool {
        !id.is_empty() && id.len() <= 512 && id.bytes().all(|byte| byte.is_ascii_graphic())
    }

    fn snapshot(&self, identity: &Identity, now: i64) -> Option<ThreadCursor> {
        if !Self::valid_id(&self.id) {
            return None;
        }
        Some(ThreadCursor {
            version: VERSION,
            at: now,
            identity: identity.digest(),
            count: self.history.len(),
            history: history_digest(&self.history)?,
            standing: identity.standing(),
            id: self.id.clone(),
            replayed: self.replayed,
            paused: self.paused,
        })
    }

    fn restore(row: &ThreadCursor, history: &[Value]) -> Option<Self> {
        let prefix = history.get(..row.count)?;
        if prefix.is_empty() || !Self::valid_id(&row.id) || row.history != history_digest(prefix)? {
            return None;
        }
        Some(Self {
            id: row.id.clone(),
            history: prefix.to_vec(),
            replayed: row.replayed,
            paused: row.paused,
        })
    }
}

fn small_history(history: &[Value]) -> bool {
    history
        .iter()
        .map(|message| message.to_string().len())
        .sum::<usize>()
        <= MAX_HISTORY_BYTES
}

fn ask_for_threads(headers: &mut Headers) {
    let beta = headers.entry("anthropic-beta".into()).or_default();
    if beta.split(',').any(|v| v.trim() == BETA) {
        return;
    }
    if !beta.is_empty() {
        beta.push(',');
    }
    beta.push_str(BETA);
}

impl Plan {
    pub(super) fn invalid_input(&self) -> bool {
        self.invalid_input
    }

    /// Only bypass leaves the full prompt and its cache markers unchanged.
    pub(super) fn can_replay(&self) -> bool {
        self.bypass
    }

    #[cfg(test)]
    fn wire(&self, original: &HttpRequest) -> HttpRequest {
        self.encode(original, &mut FieldCache::default())
    }

    /// The body without the prefix of the thread: its system, its tools and its first
    /// `count` messages.
    fn continuation(&self, count: usize, id: &str) -> Map<String, Value> {
        let fields = self.body.iter();
        let mut fields: Map<_, _> = fields
            .filter(|(key, _)| !matches!(key.as_str(), "system" | "tools"))
            .map(|(key, value)| {
                let value = if key == "messages" {
                    let new = value.as_array().and_then(|rows| rows.get(count..));
                    Value::Array(new.unwrap_or_default().to_vec())
                } else {
                    value.clone()
                };
                (key.clone(), value)
            })
            .collect();
        let link = Link::Continue {
            previous_message_id: id,
        };
        fields.insert("thread".into(), json!(link));
        fields
    }

    /// How many leading messages lose their thinking blocks.
    fn stale_thinking(&self) -> usize {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Thinking<'a> {
            #[serde(borrow, deserialize_with = "foreign::object")]
            block_binding: Binding<'a>,
        }
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Binding<'a> {
            #[serde(borrow, deserialize_with = "foreign::text")]
            prefix_mismatch_behavior: Cow<'a, str>,
        }
        let fields = &self.identity.fields;
        let thinking = fields.thinking.as_ref();
        let thinking: Thinking<'_> = thinking.map(foreign::view).unwrap_or_default();
        // A fold can replace messages at the old indices. Let the binding
        // check remove exactly the blocks that no longer match.
        let is_bound =
            messages::preserves_thinking("anthropic", fields.model().unwrap_or_default())
                && thinking.block_binding.prefix_mismatch_behavior == "drop_block";
        if is_bound { 0 } else { self.invalid_thinking }
    }

    pub(super) fn encode(&self, original: &HttpRequest, cache: &mut FieldCache) -> HttpRequest {
        let mut wire = original.clone();
        let mut body = if let Some((count, cursor)) = &self.delta {
            self.continuation(*count, &cursor.id)
        } else {
            self.body.clone()
        };
        // `plan` accepts only an object body with a message array.
        let Some(messages) = body.get_mut("messages").and_then(Value::as_array_mut) else {
            return wire;
        };
        if self.delta.is_none() && !self.bypass {
            let invalid_thinking = self.stale_thinking();
            let refused = &self.refused;
            let original = &self.starting_history;
            let mut index = 0;
            messages.retain_mut(|message| {
                let i = index;
                index += 1;
                if refused.iter().any(|r| {
                    i >= r.start
                        && i <= r.prefix.len()
                        && original.len() > r.prefix.len()
                        && original.starts_with(&r.prefix)
                }) {
                    return false;
                }
                if let Some(blocks) = message.get_mut("content").and_then(Value::as_array_mut) {
                    if i < self.refuse_from && (self.replayed || invalid_thinking != 0) {
                        remove_markers(blocks);
                    }
                    if i < invalid_thinking {
                        blocks.retain(|block| {
                            let block: Block<'_> = foreign::view(block);
                            !matches!(&*block.kind, "thinking" | "redacted_thinking")
                        });
                    }
                }
                true
            });
            if !self.disabled {
                body.insert("thread".into(), json!(Link::Create));
            }
        }
        if !self.disabled {
            ask_for_threads(&mut wire.headers);
        }
        wire.body = messages::encode_body(&body, cache);
        wire
    }

    pub(super) fn recover(&mut self, action: Repair) -> bool {
        if self.disabled {
            return false;
        }
        if action == Repair::Disable
            || (action == Repair::Miss && self.delta.as_ref().is_some_and(|(_, c)| c.replayed))
        {
            self.disabled = true;
        } else if self.delta.is_none() {
            return false;
        }
        self.delta = None;
        self.replayed = true;
        true
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Block<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "foreign::text")]
    kind: Cow<'a, str>,
}

/// A block that has only a text.
#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "snake_case", deny_unknown_fields)]
enum Lone {
    Text { text: String },
}

/// Cache markers are wire hints, not new messages. Tool arguments stay as they are.
fn remove_markers(blocks: &mut [Value]) {
    for fields in blocks.iter_mut().filter_map(Value::as_object_mut) {
        fields.remove("cache_control");
    }
}

/// The message as the next request compares it.
fn comparable(message: &Value) -> Value {
    let mut message = message.clone();
    if let Some(content) = message.get_mut("content")
        && let Some(blocks) = content.as_array_mut()
    {
        remove_markers(blocks);
        if let [block] = blocks.as_slice()
            && let Ok(Lone::Text { text }) = Lone::deserialize(block)
        {
            *content = text.into();
        }
    }
    message
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_llm_providers::{canonical::Part, ports::Method};

    fn wire(messages: Value) -> HttpRequest {
        HttpRequest {
            method: Method::Post,
            url: "http://loopback.test/v1/messages".into(),
            headers: Headers::from([("anthropic-beta".into(), "cache-beta".into())]),
            body: json!({"model":"test", "system":"system", "tools":[{"name":"run"}], "messages":messages}).to_string().into_bytes(),
        }
    }

    fn input() -> Value {
        json!([{"role":"user","content":"first"}])
    }

    fn request_with_delta() -> Value {
        json!([
            {"role":"user","content":[{"type":"text","text":"first","cache_control":{"type":"ephemeral"}}]},
            {"role":"assistant","content":"reply"},
            {"role":"user","content":"next"},
        ])
    }

    fn accepted() -> FinalResponse {
        FinalResponse {
            parts: vec![Part::from(Content::Text {
                text: "reply".into(),
            })],
            finish: Some(FinishReason::Stop),
            continuation: vis_llm_providers::canonical::ContinuationFacts {
                response_id: Some("message_1".into()),
                ..Default::default()
            },
            ..Default::default()
        }
    }

    fn body(wire: HttpRequest) -> Value {
        serde_json::from_slice(&wire.body).unwrap()
    }

    #[derive(Default)]
    struct Saved(Lock<BTreeMap<String, ThreadCursor>>);

    impl ThreadCursors for Saved {
        fn take(&self, session: &str) -> Option<ThreadCursor> {
            self.0.lock().remove(session)
        }
        fn put(&self, session: &str, cursor: &ThreadCursor) {
            self.0.lock().insert(session.into(), cursor.clone());
        }
    }

    struct Time(i64);
    impl ClockPort for Time {
        fn wall_ms(&self) -> i64 {
            self.0
        }
        fn monotonic_ms(&self) -> u64 {
            0
        }
    }

    #[test]
    fn a_restart_consumes_one_cursor_and_rejects_mismatches() {
        for (case, wall) in [
            ("match", 10),
            ("early", 8),
            ("old", 9 + TTL as i64),
            ("account", 10),
            ("history", 10),
        ] {
            let saved = Arc::new(Saved::default());
            let first = Pool::persistent(saved.clone(), Arc::new(Time(9)));
            let mut input = wire(input());
            input
                .headers
                .insert("x-api-key".into(), "sample-key".into());
            let plan = first.plan("a", &input, 0).unwrap();
            first.accept("a", plan, Some(&accepted()), false, 0);
            let mut next = wire(request_with_delta());
            next.headers.insert(
                "x-api-key".into(),
                if case == "account" {
                    "another"
                } else {
                    "sample-key"
                }
                .into(),
            );
            if case == "history" {
                let mut value = body(next.clone());
                value["messages"][0]["content"][0]["text"] = json!("changed");
                next.body = value.to_string().into_bytes();
            }
            let restarted = Pool::persistent(saved.clone(), Arc::new(Time(wall)));
            let plan = restarted.plan("a", &next, 0).unwrap();
            let send = body(plan.wire(&next));
            assert_eq!(
                send["thread"]["type"],
                if case == "match" {
                    "continue"
                } else {
                    "create"
                },
                "{case}"
            );
            assert!(saved.take("a").is_none());
        }
    }

    #[test]
    fn a_rejected_resume_does_not_consume_a_saved_pause() {
        let saved = Arc::new(Saved::default());
        let first = Pool::persistent(saved.clone(), Arc::new(Time(9)));
        let plan = first.plan("a", &wire(input()), 0).unwrap();
        let mut paused = accepted();
        paused.continuation.raw_finish_reason = Some("pause_turn".into());
        first.accept("a", plan, Some(&paused), false, 0);
        let restarted = Pool::persistent(saved.clone(), Arc::new(Time(10)));
        let wrong = wire(json!([{"role":"user","content":"wrong history"}]));
        assert!(restarted.plan("a", &wrong, 0).unwrap().invalid_input());
        let resume =
            wire(json!([{"role":"user","content":"first"},{"role":"assistant","content":"reply"}]));
        let plan = restarted.plan("a", &resume, 0).unwrap();
        assert!(!plan.invalid_input());
        let send = body(plan.wire(&resume));
        assert_eq!(send["thread"]["previous_message_id"], "message_1");
        assert_eq!(send["messages"], json!([]));
        assert!(saved.take("a").is_none());
    }

    #[test]
    fn creates_then_sends_only_the_verified_suffix() {
        let pool = Pool::default();
        let original = wire(input());
        let plan = pool.plan("a", &original, 0).unwrap();
        let first = plan.wire(&original);
        assert_eq!(
            first.headers["anthropic-beta"],
            format!("cache-beta,{BETA}")
        );
        assert_eq!(body(first)["thread"], json!({"type":"create"}));
        pool.accept("a", plan, Some(&accepted()), false, 0);
        let next = wire(request_with_delta());
        let plan = pool.plan("a", &next, 1).unwrap();
        let delta = body(plan.wire(&next));
        assert_eq!(
            delta["thread"],
            json!({"type":"continue", "previous_message_id":"message_1"})
        );
        assert_eq!(delta["messages"], json!([{"role":"user","content":"next"}]));
        assert!(delta.get("system").is_none());
        assert!(delta.get("tools").is_none());
        // A cancelled or rejected attempt cannot send the same cursor again.
        let plan = pool.plan("a", &next, 2).unwrap();
        assert_eq!(body(plan.wire(&next))["thread"]["type"], "create");
    }

    #[test]
    fn expiry_context_changes_and_other_sessions_never_reuse_the_cursor() {
        for case in [
            "elapsed",
            "different-system",
            "different-key",
            "changed-history",
            "another-session",
        ] {
            let pool = Pool::default();
            let original = wire(input());
            let plan = pool.plan("a", &original, 0).unwrap();
            pool.accept("a", plan, Some(&accepted()), false, 0);
            let mut next = wire(request_with_delta());
            let mut fields = body(next.clone());
            if case == "different-system" {
                fields["system"] = json!("changed");
            }
            if case == "different-key" {
                next.headers
                    .insert("x-api-key".into(), "another-key".into());
            }
            if case == "changed-history" {
                fields["messages"][0]["content"][0]["text"] = json!("changed");
            }
            next.body = fields.to_string().into_bytes();
            let plan = pool
                .plan(
                    if case == "another-session" { "b" } else { "a" },
                    &next,
                    if case == "elapsed" { TTL } else { 1 },
                )
                .unwrap();
            assert_eq!(body(plan.wire(&next))["thread"]["type"], "create", "{case}");
        }
    }

    #[test]
    fn recover_miss_with_full_history_and_unsupported_without_beta() {
        let pool = Pool::default();
        let original = wire(input());
        let plan = pool.plan("a", &original, 0).unwrap();
        pool.accept("a", plan, Some(&accepted()), false, 0);
        let next = wire(request_with_delta());
        let mut plan = pool.plan("a", &next, 1).unwrap();
        assert!(plan.recover(Repair::Miss));
        assert!(!plan.recover(Repair::Miss));
        let replay = body(plan.wire(&next));
        let mut full = request_with_delta();
        full[0]["content"][0]
            .as_object_mut()
            .unwrap()
            .remove("cache_control");
        assert_eq!(replay["messages"], full);
        assert_eq!(replay["thread"]["type"], "create");
        assert!(plan.recover(Repair::Disable));
        let bypass = plan.wire(&next);
        assert_eq!(bypass.headers, next.headers);
        assert_eq!(body(bypass)["messages"], full);
        pool.accept("a", plan, Some(&accepted()), false, 1);
        let plan = pool.plan("a", &next, 2).unwrap();
        assert_eq!(plan.wire(&next), next);
    }

    #[test]
    fn pause_validates_empty_delta_without_consuming_cursor_on_bad_input() {
        let pool = Pool::default();
        let original = wire(input());
        let plan = pool.plan("a", &original, 0).unwrap();
        let mut paused = accepted();
        paused.continuation.raw_finish_reason = Some("pause_turn".into());
        pool.accept("a", plan, Some(&paused), false, 0);
        let next = wire(request_with_delta());
        assert!(pool.plan("a", &next, 1).unwrap().invalid_input());
        let resume =
            wire(json!([{"role":"user","content":"first"},{"role":"assistant","content":"reply"}]));
        let plan = pool.plan("a", &resume, 2).unwrap();
        assert!(!plan.invalid_input());
        let resumed = body(plan.wire(&resume));
        assert_eq!(resumed["thread"]["previous_message_id"], "message_1");
        assert_eq!(resumed["messages"], json!([]));
    }

    #[test]
    fn refusal_does_not_continue_and_removes_matching_refused_span() {
        let pool = Pool::default();
        let first = wire(input());
        let plan = pool.plan("a", &first, 0).unwrap();
        pool.accept("a", plan, Some(&accepted()), false, 0);
        let refusal = wire(request_with_delta());
        let plan = pool.plan("a", &refusal, 1).unwrap();
        assert_eq!(body(plan.wire(&refusal))["thread"]["type"], "continue");
        pool.accept("a", plan, None, true, 1);
        let mut next = request_with_delta();
        next.as_array_mut().unwrap().extend([
            json!({"role":"assistant","content":"refusal"}),
            json!({"role":"user","content":"different"}),
        ]);
        let next = wire(next);
        let plan = pool.plan("a", &next, 2).unwrap();
        let replay = body(plan.wire(&next));
        assert_eq!(replay["thread"]["type"], "create");
        assert_eq!(replay["messages"].as_array().unwrap().len(), 3);
        assert_eq!(replay["messages"][2]["content"], "different");
    }

    #[test]
    fn bound_threads_leave_prefix_validation_to_claude_after_folding() {
        let pool = Pool::default();
        let mut http = wire(request_with_delta());
        let mut fields = body(http.clone());
        fields["model"] = json!("claude-opus-5-6");
        fields["thinking"] =
            json!({"type":"adaptive","block_binding":{"prefix_mismatch_behavior":"drop_block"}});
        for n in 0..2 {
            fields["system"] = json!(format!("prompt {n}"));
            http.body = fields.to_string().into_bytes();
            let plan = pool.plan("a", &http, n).unwrap();
            pool.accept("a", plan, Some(&accepted()), false, n);
        }
        fields["messages"][0]["content"] = json!("summary");
        fields["messages"][1]["content"] =
            json!([{"type":"thinking","signature":"new"},{"type":"text","text":"done"}]);
        http.body = fields.to_string().into_bytes();
        let plan = pool.plan("a", &http, 2).unwrap();
        assert_eq!(
            body(plan.wire(&http))["messages"][1]["content"][0]["signature"],
            "new"
        );
    }

    #[test]
    fn free_fields_keep_the_cursor_but_new_tools_remove_old_signatures() {
        let pool = Pool::default();
        let original = wire(input());
        for changed in ["max_tokens", "tools"] {
            let plan = pool.plan("a", &original, 0).unwrap();
            pool.accept("a", plan, Some(&accepted()), false, 0);
            let next = wire(request_with_delta());
            let mut fields = body(next.clone());
            if changed == "tools" {
                fields["tools"] = json!([{"name":"new-tool"}]);
                fields["messages"][1]["content"] = json!([
                    {"type":"thinking","thinking":"old","signature":"sig"},
                    {"type":"redacted_thinking","data":"old"},
                    {"type":"text","text":"reply"}
                ]);
            } else {
                fields["max_tokens"] = json!(100);
            }
            let next = HttpRequest {
                body: fields.to_string().into_bytes(),
                ..next
            };
            let plan = pool.plan("a", &next, 1).unwrap();
            let planned = body(plan.wire(&next));
            if changed == "tools" {
                assert_eq!(planned["thread"]["type"], "create");
                assert_eq!(
                    planned["messages"][1]["content"],
                    json!([{"type":"text","text":"reply"}])
                );
            } else {
                assert_eq!(planned["thread"]["type"], "continue");
                assert_eq!(planned["max_tokens"], 100);
            }
        }
    }

    #[test]
    fn explicit_null_removes_the_thread_field_without_enabling_the_beta() {
        let pool = Pool::default();
        let mut original = wire(input());
        let mut fields = body(original.clone());
        fields["thread"] = Value::Null;
        original.body = fields.to_string().into_bytes();
        let plan = pool.plan("a", &original, 0).unwrap();
        let output = plan.wire(&original);
        assert_eq!(output.headers, original.headers);
        assert!(body(output).get("thread").is_none());
    }
}
