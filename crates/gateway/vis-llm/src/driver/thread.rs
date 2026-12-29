//! An Anthropic thread is an optional cache of canonical session history.
use super::*;
use serde::{Deserialize, Serialize};
use vis_codec::etag::hex;
use vis_llm_providers::ports::Header;
use vis_llm_providers::{
    codec::messages::{Body, Change, Link, Past},
    ports::HttpRequest,
};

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
    /// `None` when the store has it.
    cursor: Option<Cursor>,
    disabled: bool,
    invalid_thinking: usize,
    refused: Vec<Refused>,
}

/// Digests of what must stay the same in a thread. The headers can have a key.
#[derive(Clone, Copy, PartialEq)]
struct Identity {
    /// The URL, the headers and the fields that a thread keeps.
    all: [u8; 32],
    /// The system prompt and the tools.
    standing: [u8; 32],
}

/// The end of a thread at the provider.
#[derive(Clone)]
struct Thread {
    id: String,
    /// How many messages it has.
    count: usize,
    replayed: bool,
    paused: bool,
}

struct Cursor {
    thread: Thread,
    history: Past,
}

struct Refused {
    prefix: Past,
    start: usize,
}

pub(super) struct Plan<'a> {
    identity: Identity,
    body: Body<'a>,
    past: Past,
    invalid_thinking: usize,
    refuse_from: usize,
    refused: Vec<Refused>,
    invalid_input: bool,
    delta: Option<Thread>,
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

    /// How to send this request. `past` has the messages of `body`.
    pub(super) fn plan<'a>(
        &self,
        session: &str,
        wire: &HttpRequest,
        mut body: Body<'a>,
        past: Past,
        now: u64,
    ) -> Plan<'a> {
        let bypass = body.take_bypass();
        let identity = Identity {
            all: body.identity(wire),
            standing: body.standing(),
        };
        let mut plan = Plan {
            identity,
            body,
            past,
            invalid_thinking: 0,
            refuse_from: 0,
            refused: Vec::new(),
            invalid_input: false,
            delta: None,
            disabled: bypass,
            replayed: false,
            bypass,
        };
        let found = self.states.lock().remove(session);
        let durable = self
            .durable
            .as_ref()
            .filter(|(store, _)| store.accepts(session));
        let saved = durable.and_then(|(store, clock)| {
            let row = store.take(session)?;
            let age = clock.wall_ms().checked_sub(row.at);
            let fresh = age.is_some_and(|age| u64::try_from(age).is_ok_and(|age| age < TTL));
            (fresh && row.version == VERSION).then_some(row)
        });
        if bypass {
            return plan;
        }
        let standing = |state: &State| state.identity.standing != identity.standing;
        let is_new_prefix = found.as_ref().is_some_and(standing)
            || saved
                .as_ref()
                .is_some_and(|row| row.standing != hex(&identity.standing));
        plan.invalid_thinking = if is_new_prefix {
            plan.past.len()
        } else {
            found.as_ref().map_or(0, |state| state.invalid_thinking)
        };
        let mut state = found
            .filter(|state| state.identity == identity && now.saturating_sub(state.touched) < TTL);
        plan.disabled = state.as_ref().is_some_and(|s| s.disabled);
        let row = saved.filter(|row| !plan.disabled && row.identity == hex(&identity.all));
        // No in-memory copy may bypass the durable consume operation.
        let (thread, matches) = if durable.is_some() {
            let thread = row
                .as_ref()
                .and_then(|row| Thread::restore(row, &plan.past));
            (thread, true)
        } else {
            let cursor = state.as_ref().and_then(|state| state.cursor.as_ref());
            let matches = cursor.is_some_and(|cursor| plan.past.starts_with(&cursor.history));
            (cursor.map(|cursor| cursor.thread.clone()), matches)
        };
        plan.invalid_input = !plan.disabled
            && match &thread {
                None => plan.past.is_empty() || row.as_ref().is_some_and(|row| row.paused),
                Some(thread) => {
                    let is_all = plan.past.len() == thread.count;
                    if thread.paused {
                        !matches || !is_all
                    } else {
                        matches && is_all
                    }
                }
            };
        if plan.invalid_input {
            // Nothing was sent. A valid continuation can still consume this cursor.
            if let (Some((store, _)), Some(row)) = (durable, row) {
                store.put(session, &row);
            }
            if let Some(state) = state {
                self.states.lock().insert(session.into(), state);
            }
            return plan;
        }
        plan.refused = state
            .as_mut()
            .map(|state| core::mem::take(&mut state.refused))
            .unwrap_or_default();
        plan.delta = thread.filter(|_| !plan.disabled && matches);
        plan.refuse_from = plan
            .delta
            .as_ref()
            .map_or(plan.past.len().saturating_sub(1), |thread| thread.count);
        plan
    }

    pub(super) fn accept(
        &self,
        session: &str,
        plan: Plan<'_>,
        reply: Option<&FinalResponse>,
        was_refused: bool,
        now: u64,
    ) {
        if plan.bypass {
            return;
        }
        let mut state = State {
            touched: now,
            identity: plan.identity,
            cursor: None,
            disabled: plan.disabled,
            invalid_thinking: plan.invalid_thinking,
            refused: plan.refused,
        };
        if was_refused {
            if plan.past.is_small() {
                if state.refused.len() == 2 {
                    state.refused.remove(0);
                }
                state.refused.push(Refused {
                    prefix: plan.past,
                    start: plan.refuse_from,
                });
            }
        } else if !plan.disabled
            && let Some(reply) = reply
        {
            state.cursor = Cursor::of(reply, plan.past, plan.body.model(), plan.replayed);
        }
        if let Some((store, clock)) = &self.durable
            && store.accepts(session)
            && let Some(cursor) = state.cursor.take()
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

impl Thread {
    fn valid_id(id: &str) -> bool {
        !id.is_empty() && id.len() <= 512 && id.bytes().all(|byte| byte.is_ascii_graphic())
    }

    fn restore(row: &ThreadCursor, past: &Past) -> Option<Self> {
        if row.count == 0 || !Self::valid_id(&row.id) || row.history != past.digest(row.count)? {
            return None;
        }
        Some(Self {
            id: row.id.clone(),
            count: row.count,
            replayed: row.replayed,
            paused: row.paused,
        })
    }
}

impl Cursor {
    /// The cursor after this reply to the messages in `past`.
    fn of(reply: &FinalResponse, past: Past, model: Option<&str>, replayed: bool) -> Option<Self> {
        let id = reply.continuation.response_id.as_ref();
        let id = id.filter(|id| !id.is_empty())?;
        let paused = reply.continuation.raw_finish_reason.as_deref() == Some("pause_turn");
        if !paused
            && !matches!(
                reply.finish,
                Some(FinishReason::Stop | FinishReason::ToolCalls | FinishReason::MaxTokens)
            )
        {
            return None;
        }
        let mut answered = reply.route.iter().zip(model);
        if answered.any(|(route, model)| route.model != model) {
            return None;
        }
        // Compare the caller's transcript, not the cleaned replay body.
        let mut history = past;
        if !history.push_reply(&reply.parts, model.unwrap_or_default()) && !paused {
            return None;
        }
        history.is_small().then(|| Self {
            thread: Thread {
                id: id.clone(),
                count: history.len(),
                replayed,
                paused,
            },
            history,
        })
    }

    fn snapshot(self, identity: &Identity, now: i64) -> Option<ThreadCursor> {
        let Self { thread, history } = self;
        if !Thread::valid_id(&thread.id) {
            return None;
        }
        Some(ThreadCursor {
            version: VERSION,
            at: now,
            identity: hex(&identity.all),
            count: thread.count,
            history: history.digest(thread.count)?,
            standing: hex(&identity.standing),
            id: thread.id,
            replayed: thread.replayed,
            paused: thread.paused,
        })
    }
}

fn ask_for_threads(headers: &mut Headers) {
    let beta = headers.get(Header::AnthropicBeta).unwrap_or_default();
    if beta.split(',').any(|v| v.trim() == BETA) {
        return;
    }
    let beta = match beta {
        "" => BETA.into(),
        others => format!("{others},{BETA}"),
    };
    headers.insert(Header::AnthropicBeta, beta);
}

impl Plan<'_> {
    pub(super) fn invalid_input(&self) -> bool {
        self.invalid_input
    }

    /// Only bypass leaves the full prompt and its cache markers unchanged.
    pub(super) fn can_replay(&self) -> bool {
        self.bypass
    }

    /// Give `wire` the body and the headers of this attempt.
    pub(super) fn write(&self, wire: &mut HttpRequest) {
        if !self.disabled {
            ask_for_threads(&mut wire.headers);
        }
        wire.body = match &self.delta {
            Some(thread) => self.body.encode_next(thread.count, &thread.id),
            None if self.bypass => self.body.encode(),
            None => self.body.encode_changed(&self.change()),
        };
    }

    /// How the full request differs from the one that the caller made.
    fn change(&self) -> Change<'static> {
        // A fold can replace messages at the old indices. Let the binding
        // check remove exactly the blocks that no longer match.
        let thoughtless = if self.body.drops_stale_thinking() {
            0
        } else {
            self.invalid_thinking
        };
        let dropped = self
            .refused
            .iter()
            .filter(|r| self.past.len() > r.prefix.len() && self.past.starts_with(&r.prefix))
            .map(|r| r.start..=r.prefix.len());
        Change {
            link: (!self.disabled).then_some(Link::Create),
            unmarked: if self.replayed || thoughtless != 0 {
                self.refuse_from
            } else {
                0
            },
            thoughtless,
            dropped: dropped.collect(),
        }
    }

    pub(super) fn recover(&mut self, action: Repair) -> bool {
        if self.disabled {
            return false;
        }
        if action == Repair::Disable
            || (action == Repair::Miss && self.delta.as_ref().is_some_and(|thread| thread.replayed))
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

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_llm_providers::canonical::{Message, Part, Role, ToolDefinition};

    /// One request with the options of its provider.
    #[derive(Clone)]
    struct Call {
        request: CanonicalRequest,
        facts: ProviderFacts,
    }

    fn text(role: Role, text: &str) -> Message {
        Message::new(role, vec![Content::Text { text: text.into() }.into()])
    }

    fn tool(name: &str) -> ToolDefinition {
        ToolDefinition {
            name: name.into(),
            description: None,
            schema: json!({"type":"object"}),
        }
    }

    fn call(messages: Vec<Message>) -> Call {
        let mut all = vec![text(Role::System, "system")];
        all.extend(messages);
        Call {
            request: CanonicalRequest {
                model: "test".into(),
                messages: all,
                tools: vec![tool("run")].into(),
                cache_key: Some("key".into()),
                ..CanonicalRequest::default()
            },
            facts: ProviderFacts {
                provider: "anthropic".into(),
                base_url: "http://loopback.test/v1".into(),
                headers: Headers::from([(Header::AnthropicBeta, "cache-beta".into())]),
                ..ProviderFacts::default()
            },
        }
    }

    fn input() -> Call {
        call(vec![text(Role::User, "first")])
    }

    /// The first message has a cache mark, as the newest one of the request before it.
    fn next() -> Call {
        let mut first = text(Role::User, "first");
        first.parts.first_mut().unwrap().cache = Some(CacheTtl::FiveMinutes);
        call(vec![
            first,
            text(Role::Assistant, "reply"),
            text(Role::User, "next"),
        ])
    }

    /// The talk that ends with the paused reply.
    fn resumed() -> Call {
        call(vec![
            text(Role::User, "first"),
            text(Role::Assistant, "reply"),
        ])
    }

    fn accepted() -> FinalResponse {
        FinalResponse {
            parts: vec![Part::from(Content::Text {
                text: "reply".into(),
            })]
            .into(),
            finish: Some(FinishReason::Stop),
            continuation: vis_llm_providers::canonical::ContinuationFacts {
                response_id: Some("message_1".into()),
                ..Default::default()
            },
            ..Default::default()
        }
    }

    fn paused() -> FinalResponse {
        let mut paused = accepted();
        paused.continuation.raw_finish_reason = Some("pause_turn".into());
        paused
    }

    impl Call {
        fn plan(&self, pool: &Pool, session: &str, now: u64) -> Plan<'_> {
            let (wire, body) = messages::prepare_request(&self.request, &self.facts);
            let past = body.past().unwrap();
            pool.plan(session, &wire, body, past, now)
        }

        fn wire(&self, plan: &Plan<'_>) -> HttpRequest {
            let (mut wire, _) = messages::prepare_request(&self.request, &self.facts);
            plan.write(&mut wire);
            wire
        }

        fn body(&self, plan: &Plan<'_>) -> Value {
            serde_json::from_slice(&self.wire(plan).body).unwrap()
        }

        /// Send the first request of a thread and get `reply`.
        fn answered(&self, pool: &Pool, reply: &FinalResponse, now: u64) {
            let plan = self.plan(pool, "a", now);
            pool.accept("a", plan, Some(reply), false, now);
        }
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
            let key = |call: &mut Call, key: &str| {
                call.facts.headers.insert(Header::ApiKey, key.to_owned());
            };
            let mut input = input();
            key(&mut input, "sample-key");
            input.answered(&first, &accepted(), 0);
            let mut next = next();
            let is_other = case == "account";
            key(&mut next, if is_other { "another" } else { "sample-key" });
            if case == "history" {
                next.request.messages[1] = text(Role::User, "changed");
            }
            let restarted = Pool::persistent(saved.clone(), Arc::new(Time(wall)));
            let plan = next.plan(&restarted, "a", 0);
            assert_eq!(
                next.body(&plan)["thread"]["type"],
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

    /// A gateway of an earlier version saved this row. Its digests must stay the same, or a
    /// restart loses each thread.
    #[test]
    fn a_saved_cursor_keeps_its_digests() {
        let saved = Arc::new(Saved::default());
        let pool = Pool::persistent(saved.clone(), Arc::new(Time(9)));
        input().answered(&pool, &accepted(), 0);
        let row = saved.take("a").unwrap();
        assert_eq!(
            json!(row),
            json!({
                "version": 1,
                "at": 9,
                "identity": "73e3a48444f63df557b0ecd8bb8ee1e09f695c362e2fe1b180c1fd7ce9088a11",
                "count": 2,
                "history": "0b310d509594e4c733d146286e8110e92f96e53dff178e3ab5ee73565204320f",
                "standing": "6aa7d1a8b2a8693f47220dfc76134d62aa03606baf2ecccf5fdfe529131de72e",
                "id": "message_1",
                "replayed": false,
                "paused": false,
            })
        );
    }

    #[test]
    fn a_rejected_resume_does_not_consume_a_saved_pause() {
        let saved = Arc::new(Saved::default());
        let first = Pool::persistent(saved.clone(), Arc::new(Time(9)));
        input().answered(&first, &paused(), 0);
        let restarted = Pool::persistent(saved.clone(), Arc::new(Time(10)));
        let wrong = call(vec![text(Role::User, "wrong history")]);
        assert!(wrong.plan(&restarted, "a", 0).invalid_input());
        let resume = resumed();
        let plan = resume.plan(&restarted, "a", 0);
        assert!(!plan.invalid_input());
        let send = resume.body(&plan);
        assert_eq!(send["thread"]["previous_message_id"], "message_1");
        assert_eq!(send["messages"], json!([]));
        assert!(saved.take("a").is_none());
    }

    #[test]
    fn creates_then_sends_only_the_verified_suffix() {
        let pool = Pool::default();
        let original = input();
        let plan = original.plan(&pool, "a", 0);
        assert_eq!(
            original
                .wire(&plan)
                .headers
                .get(Header::AnthropicBeta)
                .unwrap(),
            format!("cache-beta,{BETA}")
        );
        assert_eq!(original.body(&plan)["thread"], json!({"type":"create"}));
        pool.accept("a", plan, Some(&accepted()), false, 0);
        let next = next();
        let delta = next.body(&next.plan(&pool, "a", 1));
        assert_eq!(
            delta["thread"],
            json!({"type":"continue", "previous_message_id":"message_1"})
        );
        assert_eq!(delta["messages"], json!([{"role":"user","content":"next"}]));
        assert!(delta.get("system").is_none());
        assert!(delta.get("tools").is_none());
        // A cancelled or rejected attempt cannot send the same cursor again.
        let plan = next.plan(&pool, "a", 2);
        assert_eq!(next.body(&plan)["thread"]["type"], "create");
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
            input().answered(&pool, &accepted(), 0);
            let mut next = next();
            match case {
                "different-system" => next.request.messages[0] = text(Role::System, "changed"),
                "changed-history" => next.request.messages[1] = text(Role::User, "changed"),
                "different-key" => {
                    let headers = &mut next.facts.headers;
                    headers.insert(Header::ApiKey, "another-key");
                }
                _ => {}
            }
            let session = if case == "another-session" { "b" } else { "a" };
            let now = if case == "elapsed" { TTL } else { 1 };
            let plan = next.plan(&pool, session, now);
            assert_eq!(next.body(&plan)["thread"]["type"], "create", "{case}");
        }
    }

    #[test]
    fn recover_miss_with_full_history_and_unsupported_without_beta() {
        let pool = Pool::default();
        input().answered(&pool, &accepted(), 0);
        let next = next();
        let mut plan = next.plan(&pool, "a", 1);
        assert!(plan.recover(Repair::Miss));
        assert!(!plan.recover(Repair::Miss));
        let replay = next.body(&plan);
        let full = json!([
            {"role":"user","content":[{"type":"text","text":"first"}]},
            {"role":"assistant","content":"reply"},
            {"role":"user","content":"next"},
        ]);
        assert_eq!(replay["messages"], full);
        assert_eq!(replay["thread"]["type"], "create");
        assert!(plan.recover(Repair::Disable));
        assert_eq!(
            next.wire(&plan).headers.get(Header::AnthropicBeta).unwrap(),
            "cache-beta"
        );
        assert_eq!(next.body(&plan)["messages"], full);
        pool.accept("a", plan, Some(&accepted()), false, 1);
        let plan = next.plan(&pool, "a", 2);
        let direct = messages::build_request(&next.request, &next.facts);
        assert_eq!(next.wire(&plan), direct);
    }

    #[test]
    fn pause_validates_empty_delta_without_consuming_cursor_on_bad_input() {
        let pool = Pool::default();
        input().answered(&pool, &paused(), 0);
        assert!(next().plan(&pool, "a", 1).invalid_input());
        let resume = resumed();
        let plan = resume.plan(&pool, "a", 2);
        assert!(!plan.invalid_input());
        let resumed = resume.body(&plan);
        assert_eq!(resumed["thread"]["previous_message_id"], "message_1");
        assert_eq!(resumed["messages"], json!([]));
    }

    #[test]
    fn refusal_does_not_continue_and_removes_matching_refused_span() {
        let pool = Pool::default();
        input().answered(&pool, &accepted(), 0);
        let refusal = next();
        let plan = refusal.plan(&pool, "a", 1);
        assert_eq!(refusal.body(&plan)["thread"]["type"], "continue");
        pool.accept("a", plan, None, true, 1);
        let mut next = next();
        next.request.messages.extend([
            text(Role::Assistant, "refusal"),
            text(Role::User, "different"),
        ]);
        let replay = next.body(&next.plan(&pool, "a", 2));
        assert_eq!(replay["thread"]["type"], "create");
        assert_eq!(replay["messages"].as_array().unwrap().len(), 3);
        assert_eq!(replay["messages"][2]["content"], "different");
    }

    fn thinking(text: &str, signature: &str) -> Part {
        Part::from(Content::Thinking {
            text: text.into(),
            signature: Some(signature.into()),
            redacted: text.is_empty(),
        })
    }

    #[test]
    fn bound_threads_leave_prefix_validation_to_claude_after_folding() {
        let pool = Pool::default();
        let mut next = next();
        next.request.model = "claude-opus-5-6".into();
        next.facts.anthropic_thinking = Some(vis_llm_providers::codec::AnthropicThinking::Adaptive);
        for n in 0..2 {
            next.request.messages[0] = text(Role::System, &format!("prompt {n}"));
            next.answered(&pool, &accepted(), n);
        }
        next.request.messages[1] = text(Role::User, "summary");
        let done = Part::from(Content::Text {
            text: "done".into(),
        });
        let parts = vec![thinking("thought", "new"), done];
        next.request.messages[2] = Message::new(Role::Assistant, parts);
        let plan = next.plan(&pool, "a", 2);
        assert_eq!(
            next.body(&plan)["messages"][1]["content"][0]["signature"],
            "new"
        );
    }

    #[test]
    fn free_fields_keep_the_cursor_but_new_tools_remove_old_signatures() {
        let pool = Pool::default();
        for changed in ["max_tokens", "tools"] {
            input().answered(&pool, &accepted(), 0);
            let mut next = next();
            if changed == "tools" {
                next.request.tools = vec![tool("new-tool")].into();
                let reply = Part::from(Content::Text {
                    text: "reply".into(),
                });
                let parts = vec![thinking("old", "sig"), thinking("", "old"), reply];
                next.request.messages[2] = Message::new(Role::Assistant, parts);
            } else {
                next.request.max_tokens = Some(100);
            }
            let planned = next.body(&next.plan(&pool, "a", 1));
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
        let mut original = input();
        let options = &mut original.facts.extra_body;
        options.insert("thread".into(), Value::Null);
        let plan = original.plan(&pool, "a", 0);
        let output = original.wire(&plan);
        assert_eq!(
            output.headers.get(Header::AnthropicBeta).unwrap(),
            "cache-beta"
        );
        assert!(original.body(&plan).get("thread").is_none());
    }

    #[test]
    fn a_long_history_starts_no_thread() {
        let saved = Arc::new(Saved::default());
        let pool = Pool::persistent(saved.clone(), Arc::new(Time(9)));
        let long = "long ".repeat(60_000);
        let long = call(vec![text(Role::User, &long), text(Role::User, "more")]);
        long.answered(&pool, &accepted(), 0);
        assert!(saved.take("a").is_none());
        let plan = long.plan(&pool, "a", 1);
        assert_eq!(long.body(&plan)["messages"].as_array().unwrap().len(), 2);
    }
}
