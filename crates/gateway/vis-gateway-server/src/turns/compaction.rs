//! Compaction as in Pi: one cut in the history. A summary replaces everything before the
//! cut, and the recent part stays word for word. The journal is never rewritten.
use super::*;
use crate::store::folds::Entry;
use canonical::{CanonicalRequest, Content};
use driver::{CallRequest, Provider, ProviderFrame};
use std::future::poll_fn;
use vis_engine::{
    fold::{FoldSnapshot, Ledger, Scope, TransportReason},
    request_health::{estimate_input, estimate_message},
    transcript::answer_text,
};
use vis_llm_providers::canonical::{Route, Usage};

pub(super) mod usage;

/// The recent part of the history that stays word for word, as in Pi.
const KEEP_RECENT_TOKENS: u64 = 20_000;

/// The longest tool result in the text that the summary is made from, as in Pi.
const TOOL_RESULT_CHARS: usize = 2000;

/// The smallest part of a conversation for one summary call. No real window is so small.
const MIN_PART_BYTES: usize = 4000;

const SUMMARY_SYSTEM: &str = "You are a context summarization assistant. Your task is to read a conversation between a user and an AI assistant, then produce a structured summary following the exact format specified.

Do NOT continue the conversation. Do NOT respond to any questions in the conversation. ONLY output the structured summary.";

const SUMMARY_PROMPT: &str = "The messages above are a conversation to summarize. Create a structured context checkpoint summary that another LLM will use to continue the work. If the conversation starts with an earlier summary, preserve its information and fold the newer messages into it.

Use this EXACT format:

## Goal
[What is the user trying to accomplish? Can be multiple items if the session covers different tasks.]

## Constraints & Preferences
- [Any constraints, preferences, or requirements mentioned by user]
- [Or \"(none)\" if none were mentioned]

## Progress
### Done
- [x] [Completed tasks/changes]

### In Progress
- [ ] [Current work]

### Blocked
- [Issues preventing progress, if any]

## Key Decisions
- **[Decision]**: [Brief rationale]

## Next Steps
1. [Ordered list of what should happen next]

## Critical Context
- [Any data, examples, or references needed to continue]
- [Or \"(none)\" if not applicable]

Keep each section concise. Preserve exact file paths, function names, and error messages.";

/// The prompt of a summary. The next model gets an open goal word for word beside it. The
/// summary must not have the goal too: it would stay there after the goal ends.
fn summary_prompt(goal: Option<&str>) -> String {
    let Some(goal) = goal else {
        return SUMMARY_PROMPT.into();
    };
    format!(
        "{SUMMARY_PROMPT}\n\nThe session has this open goal. While it is open, the other LLM gets it word for word beside your summary:\n\n<goal>\n{goal}\n</goal>\n\nDo not copy, reword, shorten or narrow it. Under \"## Goal\" write only what the user asked beyond it. Keep all progress and evidence that the goal needs."
    )
}

/// The part of the history that a summary hides.
#[derive(Clone, Copy, Debug)]
struct Fold {
    /// The first place that stays.
    cut: Scope,
    /// The turn that set the open goal.
    goal: Option<u64>,
}

impl Fold {
    /// The request of a split turn and of the open goal stays: a step fold never hides the
    /// words of the user.
    fn hides(self, place: Scope) -> bool {
        if place.turn < self.cut.turn {
            return self.goal != Some(place.turn) || place.iteration > 0;
        }
        place.turn == self.cut.turn && (1..self.cut.iteration).contains(&place.iteration)
    }
}

fn is_summary(message: &Message) -> bool {
    matches!(
        message.parts.kind(),
        Some(
            MessageKind::FoldSummary
                | MessageKind::ProactiveSummary
                | MessageKind::EmergencySummary
        )
    )
}

/// One place where the recent part of the history can start.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Cut {
    /// The index of the first entry that stays.
    at: usize,
    /// The tokens from there to the end.
    recent: u64,
    /// The tokens before the cut that no summary hides: the words of the user in a split turn
    /// and in the turn of the open goal.
    words: u64,
}

/// The number of entries in which a cut keeps an unread step whole. The model has not read the
/// results of a last step without an answer.
fn until_unread(entries: &[Entry]) -> usize {
    let is_assistant = |entry: &Entry| entry.message.role == Role::Assistant;
    let unread = entries.iter().rposition(is_assistant).filter(|at| {
        entries
            .get(*at)
            .is_some_and(|entry| entry.message.parts.kind() == Some(MessageKind::ToolCall))
    });
    unread.map_or(entries.len(), |at| at.saturating_add(1))
}

/// Cut at the first start whose recent part is not longer than `keep` allows. `tokens` has
/// the size of each entry, and `keep` gets the `words` of the cut. When no start is good,
/// cut at the last one in the first `end` entries. The answer is `None` when a summary would
/// hide nothing new.
fn find_cut(
    entries: &[Entry],
    end: usize,
    tokens: &[u64],
    goal: Option<u64>,
    keep: impl Fn(u64) -> u64,
) -> Option<Cut> {
    let mut recent: u64 = tokens.iter().sum();
    let mut found = None;
    let mut goal_words = 0_u64;
    for (at, (entry, size)) in entries.iter().zip(tokens).enumerate().take(end) {
        if entry.is_start {
            let fold = Fold {
                cut: entry.place,
                goal,
            };
            let words: u64 = entries
                .iter()
                .zip(tokens)
                .take(at)
                .rev()
                .take_while(|(old, _)| old.place.turn == entry.place.turn)
                .filter(|(old, _)| {
                    !fold.hides(old.place)
                        || old.message.parts.kind() == Some(MessageKind::UserRequest)
                })
                .map(|(_, size)| size)
                .sum();
            let words = if goal == Some(entry.place.turn) {
                words
            } else {
                words.saturating_add(goal_words)
            };
            let cut = Cut { at, recent, words };
            found = Some((cut, fold));
            if recent <= keep(words) {
                break;
            }
        }
        recent = recent.saturating_sub(*size);
        if goal == Some(entry.place.turn) && entry.place.iteration == 0 {
            goal_words = goal_words.saturating_add(*size);
        }
    }
    let (cut, fold) = found?;
    entries
        .get(..cut.at)?
        .iter()
        .any(|entry| fold.hides(entry.place) && !is_summary(&entry.message))
        .then_some(cut)
}

/// The next part of a long text and the rest. A part ends between two messages when it can.
fn split_part(text: &str, size: usize) -> (&str, &str) {
    if text.len() <= size {
        return (text, "");
    }
    let head = text
        .split_at_checked(text.floor_char_boundary(size))
        .map_or(text, |(head, _)| head);
    let end = head
        .rfind("\n\n[")
        .filter(|at| *at > size / 2)
        .or_else(|| head.rfind(char::is_whitespace).filter(|at| *at > size / 2))
        .unwrap_or(head.len());
    text.split_at_checked(end).unwrap_or((text, ""))
}

/// The text of one summary call that fits in `size` bytes, and the rest for the next call.
/// It starts with the summary of the parts before it.
fn next_part<'a>(before: Option<&str>, text: &'a str, size: usize) -> (String, &'a str) {
    let mut part = before.map_or_else(String::new, |summary| {
        let half = summary.floor_char_boundary(size / 2);
        let summary = match summary.split_at_checked(half) {
            Some((head, rest)) if !rest.is_empty() => truncated(head, rest),
            _ => summary.to_owned(),
        };
        format!("[Earlier summary]: {summary}\n\n")
    });
    let (head, rest) = split_part(text, size.saturating_sub(part.len()));
    part.push_str(head);
    if !rest.is_empty() && !rest.starts_with("\n\n[") {
        part.push_str("\n\n[... this message continues in the next part]");
    }
    (part, rest)
}

fn shortened(text: &str) -> String {
    let Some((end, _)) = text.char_indices().nth(TOOL_RESULT_CHARS) else {
        return text.to_owned();
    };
    let (head, rest) = text.split_at(end);
    truncated(head, rest)
}

fn truncated(head: &str, rest: &str) -> String {
    format!(
        "{head}\n\n[... {} more characters truncated]",
        rest.chars().count()
    )
}

/// The conversation as plain text, so that the model reads it and does not continue it.
/// Thinking, pictures and live context are left out.
fn conversation(entries: &[Entry]) -> String {
    let mut out = Vec::new();
    for Entry { message, .. } in entries {
        let speaker = match message.parts.kind() {
            Some(
                MessageKind::SystemInstruction
                | MessageKind::ContextUpdate
                | MessageKind::PressureHint
                | MessageKind::DelegatedContext,
            ) => continue,
            _ if is_summary(message) => "Earlier summary",
            Some(MessageKind::CouncilMessage) => "Council",
            Some(MessageKind::RuntimeNotice) => "Notice",
            Some(MessageKind::ToolReplay) => "Tool result",
            _ if message.role == Role::Assistant => "Assistant",
            _ => "User",
        };
        let mut calls = Vec::new();
        for part in &message.parts {
            match &part.content {
                Content::Text { text } if text.trim().is_empty() => {}
                Content::Text { text } if speaker == "Tool result" => {
                    out.push(format!("[Tool result]: {}", shortened(text)));
                }
                Content::Text { text } => out.push(format!("[{speaker}]: {text}")),
                Content::ToolResult { text, .. } => {
                    out.push(format!("[Tool result]: {}", shortened(text)));
                }
                Content::ToolCall(call) => calls.push(format!("{}({})", call.name, call.input)),
                Content::Thinking { .. }
                | Content::Image { .. }
                | Content::Video { .. }
                | Content::Audio { .. }
                | Content::Document { .. } => {}
            }
        }
        if !calls.is_empty() {
            out.push(format!("[Assistant tool calls]: {}", calls.join("; ")));
        }
    }
    out.join("\n\n")
}

/// What the summary call returned, with what the provider says it charged for it.
struct Summary {
    text: Option<String>,
    charges: Vec<(Route, Usage)>,
}

async fn summarize(
    provider: &dyn Provider,
    request: &CallRequest,
    conversation: &str,
    prompt: &str,
) -> Option<Summary> {
    let prompt = format!("<conversation>\n{conversation}\n</conversation>\n\n{prompt}");
    let call = CallRequest {
        // No output limit: the provider takes the limit of the model, as for a turn.
        request: CanonicalRequest {
            model: request.request.model.clone(),
            reasoning_effort: request.request.reasoning_effort.clone(),
            messages: vec![
                text_message(Role::System, SUMMARY_SYSTEM)
                    .with_kind(MessageKind::SystemInstruction),
                text_message(Role::User, prompt).with_kind(MessageKind::ToolReplay),
            ],
            stream: true,
            background: true,
            ..Default::default()
        }
        .into(),
        attempt: 0,
        cache: None,
        history: None,
        standing_context: None,
        turn_features: None,
        ..request.clone()
    };
    let route = request.route.clone();
    let mut stream = provider.request(call).await.ok()?;
    loop {
        match poll_fn(|cx| stream.as_mut().poll_frame(cx)).await? {
            ProviderFrame::Event(canonical::StreamEvent::Error { .. }) => return None,
            ProviderFrame::Cache(_) | ProviderFrame::Event(_) | ProviderFrame::Retry(_) => (),
            terminal @ (ProviderFrame::Reply(_)
            | ProviderFrame::Failure(_)
            | ProviderFrame::Classified(_)) => return terminal_summary(terminal, route),
        }
    }
}

fn terminal_summary(frame: ProviderFrame, route: Option<Route>) -> Option<Summary> {
    let (text, served, usage, fallback) = match frame {
        ProviderFrame::Reply(reply) => {
            let mut message = Message::new(Role::Assistant, reply.parts);
            message.finish = reply.finish;
            let text = answer_text(&message);
            (
                text,
                reply.route,
                reply.usage,
                reply.continuation.model_fallback,
            )
        }
        ProviderFrame::Classified(failure) => {
            let recovery = failure.recovery;
            (None, recovery.served, recovery.usage, recovery.fallback)
        }
        ProviderFrame::Event(_)
        | ProviderFrame::Cache(_)
        | ProviderFrame::Failure(_)
        | ProviderFrame::Retry(_) => return None,
    };
    let mut charges = Vec::new();
    if let Some(route) = served.or(route) {
        if let Some(fallback) = fallback {
            for (model, tokens) in fallback.declined {
                charges.push((
                    Route {
                        provider: route.provider.clone(),
                        model,
                    },
                    tokens,
                ));
            }
        }
        if let Some(usage) = usage {
            charges.push((route, usage));
        }
    }
    Some(Summary { text, charges })
}

/// A limit of the provider in the units of the estimate. `total` is the estimate of a request
/// that the provider counts as `measured`.
fn scaled(cap: u64, total: u64, measured: u64) -> u64 {
    let scaled = u128::from(cap)
        .saturating_mul(u128::from(total))
        .checked_div(u128::from(measured.max(total)))
        .unwrap_or_default();
    u64::try_from(scaled).unwrap_or(cap)
}

fn save_error(error: vis_engine::fold::FoldError) -> RunError {
    match error.code {
        "vis/fold-checkpoint-rejected" => RunError::StaleRun,
        _ => RunError::Store(error.message),
    }
}

fn check_snapshot(ledger: &Ledger, snapshot: &FoldSnapshot) -> Result<(), RunError> {
    if ledger.revision() != snapshot.revision() {
        return Err(RunError::StaleRun);
    }
    Ok(())
}

impl TurnPolicy {
    async fn check_saved_snapshot(
        &self,
        ledger: &Arc<Ledger>,
        snapshot: &FoldSnapshot,
    ) -> Result<(), RunError> {
        // A failed summary still needs the head check provided by the save CAS
        // on success. A different writer may not share this local ledger.
        let _publication = crate::store::folds::publication(ledger).await;
        let head = self
            .host
            .0
            .store
            .saved_folds(self.sid.clone())
            .await
            .map_err(|_| RunError::Store("Cannot check the context fold.".into()))?
            .map_err(save_error)?
            .committed_head();
        if head != snapshot.committed_head() {
            return Err(RunError::StaleRun);
        }
        check_snapshot(ledger, snapshot)
    }

    async fn save_summary(
        &self,
        ledger: &Arc<Ledger>,
        request: &CallRequest,
        cut: Scope,
        gist: String,
        snapshot: &FoldSnapshot,
        reason: TransportReason,
    ) -> Result<(), RunError> {
        let store = self.host.0.store.clone();
        let run = request.run.clone();
        let iteration = request.iteration;
        let failed = || RunError::Store("Cannot save the context fold.".into());
        let publication = crate::store::folds::publication(ledger).await;
        check_snapshot(ledger, snapshot)?;
        let head = snapshot.committed_head().ok_or(RunError::StaleRun)?;
        publication
            .publish(None, async move {
                store
                    .compact_session(run, iteration, cut, gist, (head, reason))
                    .await
                    .map_err(|_| failed())?
                    .map_err(save_error)
            })
            .await
            .map_err(|_| failed())??;
        Ok(())
    }

    /// Compact when the last measured input reached the threshold.
    pub(super) async fn compact_full(
        &self,
        provider: &dyn Provider,
        request: &CallRequest,
    ) -> Result<bool, RunError> {
        let Some(cap) = self.compaction_limit(request) else {
            return Ok(false);
        };
        let reason = TransportReason::OperatingBudget;
        let measured = self.measured.get().tokens();
        self.compact(provider, request, reason, cap, measured).await
    }

    /// Compact after the provider refused the input. The refused size is itself a limit, for
    /// a model whose window Vis does not know.
    pub(super) async fn compact_refused(
        &self,
        provider: &dyn Provider,
        request: &CallRequest,
        limit: Option<u64>,
    ) -> Result<bool, RunError> {
        let budget = self.context_budget(request, request.route.as_ref());
        let cap = limit.map_or(u64::MAX, |limit| limit.saturating_sub(limit / 10));
        let cap = cap.min(budget.auto_compress_above);
        let reason = TransportReason::Overflow;
        self.compact(provider, request, reason, cap, None).await
    }

    /// Summarize the conversation in parts that fit in `window` tokens. The summary of each
    /// part goes into the next one. One failed part fails the summary.
    async fn summarize_parts(
        &self,
        provider: &dyn Provider,
        request: &CallRequest,
        conversation: &str,
        prompt: &str,
        window: u64,
    ) -> Option<String> {
        // 2.5 bytes for each token, as before the first measurement of a route.
        let bytes = usize::try_from(window.saturating_mul(5) / 2).unwrap_or(usize::MAX);
        let size = bytes
            .saturating_sub(SUMMARY_SYSTEM.len())
            .saturating_sub(prompt.len())
            .saturating_sub(200)
            .max(MIN_PART_BYTES);
        let mut gist: Option<String> = None;
        let mut rest = conversation;
        while !rest.is_empty() {
            let (part, next) = next_part(gist.as_deref(), rest, size);
            let summary = summarize(provider, request, &part, prompt).await?;
            // The provider charged for the call whether or not its text is kept.
            for (route, usage) in summary.charges {
                self.charge(request, route, usage).await;
            }
            gist = Some(summary.text?);
            rest = next;
        }
        gist
    }

    /// Save a summary of the history before the cut. The recent part takes at most half of
    /// the room that the fixed part of the request leaves below `cap`. The fixed part is the
    /// system prompt, the tools and the words of a split turn. `measured` is what the provider
    /// counted for a request that it accepted.
    async fn compact(
        &self,
        provider: &dyn Provider,
        request: &CallRequest,
        reason: TransportReason,
        cap: u64,
        measured: Option<u64>,
    ) -> Result<bool, RunError> {
        let Some(ledger) = &self.folds else {
            return Ok(false);
        };
        let snapshot = ledger.snapshot();
        // An uncommitted ledger has no checkpoint to compare against.
        if snapshot.committed_head().is_none() {
            return Ok(false);
        }
        let entries = self.audit.entries(&snapshot);
        let (total, tokens) = self.sizes(request, &entries);
        let fixed = total.saturating_sub(tokens.iter().sum());
        // The estimate is not in the tokens of the provider, so bring the cap to its units.
        // A refused request was over the cap, whatever its estimate says.
        let room = scaled(cap, total, measured.unwrap_or(cap));
        let keep = |words: u64| {
            KEEP_RECENT_TOKENS.min(room.saturating_sub(fixed.saturating_add(words)) / 2)
        };
        let after = |cut: &Cut| fixed.saturating_add(cut.words).saturating_add(cut.recent);
        let goal = goals::shown_in(self);
        let found = find_cut(&entries, until_unread(&entries), &tokens, goal, keep);
        let found = match reason {
            // A summary has a price. Pay it only when a quarter of the room becomes free, or
            // the next steps would each pay for a new one.
            TransportReason::OperatingBudget => {
                found.filter(|cut| after(cut) <= room.saturating_sub(room / 4))
            }
            // Without a smaller request the turn fails. When nothing else is left to fold, an
            // unread step folds too.
            TransportReason::Overflow => {
                found.or_else(|| find_cut(&entries, entries.len(), &tokens, goal, keep))
            }
        };
        let Some(found) = found else {
            return Ok(false);
        };
        let Some((old, recent)) = entries.split_at_checked(found.at) else {
            return Ok(false);
        };
        let Some(cut) = recent.first().map(|entry| entry.place) else {
            return Ok(false);
        };
        let prompt = summary_prompt(goals::open_objective(self).as_deref());
        let summary = self
            .summarize_parts(provider, request, &conversation(old), &prompt, cap)
            .await;
        check_snapshot(ledger, &snapshot)?;
        let Some(mut gist) = summary else {
            self.check_saved_snapshot(ledger, &snapshot).await?;
            self.audit
                .compacted(reason, &snapshot, None, &self.images.lock());
            return Ok(false);
        };
        gist.push_str(&self.hidden_images(&Fold { cut, goal }));
        self.save_summary(ledger, request, cut, gist, &snapshot, reason)
            .await?;
        self.audit.compacted(
            reason,
            &snapshot,
            Some(&ledger.snapshot()),
            &self.images.lock(),
        );
        Ok(true)
    }

    /// The line of a summary that names the images under it.
    fn hidden_images(&self, fold: &Fold) -> String {
        let images = self.images.lock();
        let ids = images.references(|place| fold.hides(place)).join(", ");
        if ids.is_empty() {
            return String::new();
        }
        format!("\n\nImage IDs (not shown): {ids}")
    }

    /// The size of the request and of each entry, each with its pictures.
    fn sizes(&self, request: &CallRequest, entries: &[Entry]) -> (u64, Vec<u64>) {
        let images = self.images.lock();
        let messages = &request.request.messages;
        let total = estimate_input(&request.request).saturating_add(images.extra(messages));
        let unplaced = images.extra(&[]);
        let size = |entry: &Entry| {
            let pictures = images.extra(std::slice::from_ref(&entry.message));
            estimate_message(&entry.message).saturating_add(pictures.saturating_sub(unplaced))
        };
        (total, entries.iter().map(size).collect())
    }

    /// Charge the summary call to the turn. The next saved step carries its price and its
    /// tokens; the measured request, the pressure sample, the cache and the step count of
    /// the turn stay those of the calls the user sees.
    async fn charge(&self, request: &CallRequest, route: Route, usage: Usage) {
        let rates = self.host.0.factories.pricing(&route);
        let call = usage::SideCall::new(
            i64::try_from(self.host.wall_ms()).unwrap_or(i64::MAX),
            route,
            usage,
            rates.as_ref(),
        );
        self.state
            .lock()
            .await
            .observations
            .entry(request.run.turn_id.clone())
            .or_default()
            .side_calls
            .push(call);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(turn: u64, iteration: u64, kind: MessageKind, size: usize) -> Entry {
        let role = match kind {
            MessageKind::AssistantResponse | MessageKind::ToolCall => Role::Assistant,
            _ => Role::User,
        };
        Entry {
            // Four bytes are a token, and each message costs four more.
            message: text_message(role, "x".repeat(size * 4 - 16)).with_kind(kind),
            place: Scope { turn, iteration },
            is_start: matches!(kind, MessageKind::UserRequest | MessageKind::ToolCall),
        }
    }

    /// Two turns. Each has a request, two steps of a call and a result, and a reply.
    fn two_turns() -> Vec<Entry> {
        let mut entries = Vec::new();
        for turn in 1..=2 {
            entries.push(entry(turn, 0, MessageKind::UserRequest, 10));
            for step in 1..=2 {
                entries.push(entry(turn, step, MessageKind::ToolCall, 10));
                entries.push(entry(turn, step, MessageKind::ToolResult, 100));
            }
            entries.push(entry(turn, 0, MessageKind::AssistantResponse, 10));
        }
        entries
    }

    fn cut(entries: &[Entry], keep: u64) -> Option<usize> {
        let tokens: Vec<_> = entries
            .iter()
            .map(|entry| estimate_message(&entry.message))
            .collect();
        find_cut(entries, until_unread(entries), &tokens, None, |_| keep).map(|cut| cut.at)
    }

    fn cut_place(entries: &[Entry], keep: u64) -> Option<(u64, u64)> {
        let place = entries.get(cut(entries, keep)?)?.place;
        Some((place.turn, place.iteration))
    }

    #[test]
    fn a_cut_never_separates_a_call_from_its_result() {
        let entries = two_turns();
        for keep in 1..=500 {
            if let Some(cut) = cut(&entries, keep) {
                assert!(entries[cut].is_start, "{keep}");
            }
        }
        // The reply, the result and the call of the last step.
        assert_eq!(cut_place(&entries, 120), Some((2, 2)));
        // The first step does not fit whole, so its result goes with its call.
        assert_eq!(cut_place(&entries, 200), Some((2, 2)));
        assert_eq!(cut_place(&entries, 230), Some((2, 1)));
        assert_eq!(cut_place(&entries, 240), Some((2, 0)));
        assert_eq!(cut_place(&entries, 5000), None);
    }

    #[test]
    fn a_last_step_longer_than_the_recent_part_stays_whole() {
        let mut entries = two_turns();
        entries.pop();
        assert_eq!(cut_place(&entries, 50), Some((2, 2)));
        // One step alone leaves nothing to fold.
        let one: Vec<_> = entries.drain(..3).collect();
        assert_eq!(cut_place(&one, 50), None);
    }

    #[test]
    fn a_result_that_the_model_has_not_read_stays_whole() {
        let mut entries = two_turns();
        entries.pop();
        let steer = Entry {
            place: Scope {
                turn: 2,
                iteration: 3,
            },
            is_start: true,
            ..entry(2, 3, MessageKind::CouncilMessage, 10)
        };
        entries.push(steer);
        assert_eq!(cut_place(&entries, 50), Some((2, 2)));
        // After an answer, the new message can be the first one that stays.
        entries.insert(
            entries.len() - 1,
            entry(2, 2, MessageKind::AssistantResponse, 10),
        );
        assert_eq!(cut_place(&entries, 15), Some((2, 3)));
    }

    #[test]
    fn an_earlier_summary_alone_is_not_summarized_again() {
        let mut entries = vec![entry(1, 0, MessageKind::ProactiveSummary, 100)];
        entries.extend(two_turns().drain(6..));
        assert_eq!(cut_place(&entries, 240), None);
        assert_eq!(cut_place(&entries, 120), Some((2, 2)));
    }

    #[test]
    fn a_split_turn_keeps_its_request() {
        let cut = Scope {
            turn: 2,
            iteration: 2,
        };
        for (turn, iteration, folded) in [
            (1, 0, true),
            (1, 9, true),
            (2, 0, false),
            (2, 1, true),
            (2, 2, false),
            (3, 0, false),
        ] {
            let fold = Fold { cut, goal: None };
            assert_eq!(fold.hides(Scope { turn, iteration }), folded);
        }
    }

    #[test]
    fn the_words_of_an_open_goal_are_not_a_reason_for_a_summary() {
        let entries = two_turns();
        let tokens: Vec<_> = entries
            .iter()
            .map(|entry| estimate_message(&entry.message))
            .collect();
        let find = |entries: &[Entry], tokens: &[u64], goal| {
            find_cut(entries, entries.len(), tokens, goal, |_| 240)
        };
        let cut = find(&entries, &tokens, None).unwrap();
        assert_eq!((cut.at, cut.words), (6, 0));
        // The request and the reply of the goal turn stay.
        let cut = find(&entries, &tokens, Some(1)).unwrap();
        assert_eq!((cut.at, cut.words), (6, 20));
        // Its steps are folded already, so a new summary would hide nothing.
        let keep = |at: &usize| *at == 0 || *at > 4;
        let at: Vec<_> = (0..entries.len()).filter(keep).collect();
        let entries: Vec<_> = at.iter().map(|at| entries[*at].clone()).collect();
        let tokens: Vec<_> = at.iter().map(|at| tokens[*at]).collect();
        assert_eq!(find(&entries, &tokens, Some(1)), None);
        assert!(find(&entries, &tokens, None).is_some());
    }

    #[test]
    fn compaction_receives_the_author_with_the_words_not_in_the_system_prefix() {
        let author = vis_store::MessageAuthors::member("session", "person");
        let mut row = entry(1, 0, MessageKind::UserRequest, 10);
        row.message = crate::store::turns::authors::initial(&author, "request");
        let rendered = conversation(&[row]);
        assert_eq!(
            rendered,
            format!(
                "[User]: {}",
                crate::store::turns::authors::framed(Some(&author), "request")
            )
        );
    }

    #[test]
    fn the_conversation_is_plain_text_with_short_results() {
        let mut entries = vec![entry(1, 0, MessageKind::ProactiveSummary, 10)];
        entries.push(entry(1, 0, MessageKind::ContextUpdate, 10));
        let mut call = text_message(Role::Assistant, "checking");
        call.parts.push(
            Content::Thinking {
                text: "secret thought".into(),
                signature: None,
                redacted: false,
            }
            .into(),
        );
        call.parts.push(
            Content::ToolCall(canonical::ToolCall {
                id: "a".into(),
                name: "read".into(),
                input: json!({"path":"a.rs"}),
            })
            .into(),
        );
        let result = Message::new(
            Role::User,
            vec![
                Content::ToolResult {
                    id: "a".into(),
                    text: "ż".repeat(2003),
                    is_error: false,
                }
                .into(),
            ],
        );
        for message in [call, result] {
            entries.push(Entry {
                message,
                place: Scope::default(),
                is_start: false,
            });
        }
        let kept = "ż".repeat(2000);
        let summary = "x".repeat(24);
        assert_eq!(
            conversation(&entries),
            format!(
                "[Earlier summary]: {summary}\n\n[Assistant]: checking\n\n[Assistant tool calls]: read({{\"path\":\"a.rs\"}})\n\n[Tool result]: {kept}\n\n[... 3 more characters truncated]"
            )
        );
    }

    #[test]
    fn a_long_conversation_goes_out_in_parts_without_a_loss() {
        let long = format!("[User]: {}", "żółw ".repeat(3000));
        let text = format!("[User]: one\n\n[Assistant]: two\n\n{long}\n\n[User]: three");
        let (mut rest, mut before, mut all) = (text.as_str(), None, String::new());
        let gist = "g".repeat(5000);
        while !rest.is_empty() {
            let (part, next) = next_part(before, rest, 4000);
            assert!(part.len() < 4200, "{}", part.len());
            if before.is_some() {
                assert!(part.starts_with("[Earlier summary]: ggg"));
                assert!(part.contains("[... 3000 more characters truncated]"));
            }
            let is_split = part.ends_with("[... this message continues in the next part]");
            assert_eq!(is_split, !next.is_empty() && !next.starts_with("\n\n["));
            let (head, tail) = rest.split_at(rest.len() - next.len());
            assert!(part.contains(head));
            all.push_str(head);
            before = Some(gist.as_str());
            rest = tail;
        }
        assert_eq!(all, text);
    }

    #[test]
    fn classified_summary_retains_paid_usage_without_text() {
        let mut failure = vis_engine::provider_failure::Failure::from_stream(
            canonical::StreamFailure {
                code: Some("max_tokens".into()),
                message: "limited".into(),
                status: None,
                reached_output: true,
            },
            0,
        );
        let served = Route {
            provider: "anthropic".into(),
            model: "claude-opus-5-6".into(),
        };
        let usage = Usage {
            output: 4096,
            ..Default::default()
        };
        let declined = Route {
            provider: served.provider.clone(),
            model: "claude-sonnet-5-6".into(),
        };
        let prior = Usage {
            input: 42,
            ..Default::default()
        };
        failure.recovery.fallback = Some(canonical::ModelFallback {
            from: declined.model.clone(),
            to: served.model.clone(),
            declined: vec![(declined.model.clone(), prior.clone())],
            category: None,
        });
        failure.recovery.served = Some(served.clone());
        failure.recovery.usage = Some(usage.clone());
        let summary = terminal_summary(ProviderFrame::Classified(Box::new(failure)), None).unwrap();
        assert_eq!(summary.text, None);
        assert_eq!(summary.charges, [(declined, prior), (served, usage)]);
    }

    #[test]
    fn summary_cannot_adopt_a_later_checkpoint() {
        let ledger = Ledger::default();
        let empty = ledger.snapshot();
        ledger.install(FoldSnapshot::committed((1, 2), vec![]));
        assert!(matches!(
            check_snapshot(&ledger, &empty),
            Err(RunError::StaleRun)
        ));
        let before = ledger.snapshot();
        ledger.install(FoldSnapshot::committed((1, 3), vec![]));
        assert!(matches!(
            check_snapshot(&ledger, &before),
            Err(RunError::StaleRun)
        ));
    }
}
