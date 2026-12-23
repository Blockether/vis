//! Compaction as in Pi: one cut in the history. A summary replaces everything before the
//! cut, and the recent part stays word for word. The journal is never rewritten.
use super::*;
use crate::store::folds::Entry;
use canonical::{CanonicalRequest, Content};
use driver::{CallRequest, Provider, ProviderFrame};
use std::future::poll_fn;
use vis_engine::{
    fold::{FoldSnapshot, Ledger, Scope, TransportReason},
    request_health::estimate_message,
    transcript::answer_text,
};
use vis_llm_providers::canonical::{Route, Usage};

pub(super) mod usage;

/// The recent part of the history that stays word for word, as in Pi.
const KEEP_RECENT_TOKENS: u64 = 20_000;

/// The longest tool result in the text that the summary is made from, as in Pi.
const TOOL_RESULT_CHARS: usize = 2000;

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

/// A summary up to `cut` hides this place. The request of a split turn stays: a step fold
/// never hides the words of the user.
fn is_folded(place: Scope, cut: Scope) -> bool {
    place.turn < cut.turn
        || (place.turn == cut.turn && (1..cut.iteration).contains(&place.iteration))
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

fn tokens(entry: &Entry) -> u64 {
    estimate_message(&entry.message)
}

/// The index of the first entry that stays. Go back from the end until `keep` tokens are
/// kept, then cut at the first start from there on. When the last step alone is longer, cut
/// before that step. The answer is `None` when a summary would hide nothing new.
fn find_cut(entries: &[Entry], keep: u64) -> Option<usize> {
    let mut kept = 0u64;
    let full = entries.iter().rposition(|entry| {
        kept = kept.saturating_add(tokens(entry));
        kept >= keep
    })?;
    let is_start = |entry: &Entry| entry.is_start;
    let cut = entries
        .iter()
        .skip(full)
        .position(is_start)
        .map(|offset| full + offset)
        .or_else(|| entries.iter().rposition(is_start))?;
    let place = entries.get(cut)?.place;
    entries
        .get(..cut)?
        .iter()
        .any(|entry| is_folded(entry.place, place) && !is_summary(&entry.message))
        .then_some(cut)
}

fn shortened(text: &str) -> String {
    let Some((end, _)) = text.char_indices().nth(TOOL_RESULT_CHARS) else {
        return text.to_owned();
    };
    let (head, rest) = text.split_at(end);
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
) -> Option<Summary> {
    let prompt = format!("<conversation>\n{conversation}\n</conversation>\n\n{SUMMARY_PROMPT}");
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
            terminal => return terminal_summary(terminal, route),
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
        _ => return None,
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
        ledger: &Rc<Ledger>,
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
        ledger: &Rc<Ledger>,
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
        self.compact(provider, request, reason, |_| cap).await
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
        let limit = limit.unwrap_or(u64::MAX).min(budget.auto_compress_above);
        let reason = TransportReason::Overflow;
        self.compact(provider, request, reason, |entries| {
            limit.min(entries.iter().map(tokens).sum())
        })
        .await
    }

    /// Save a summary of the history before the cut. The recent part takes at most half of
    /// `room`, so that a small window also gets free space.
    async fn compact(
        &self,
        provider: &dyn Provider,
        request: &CallRequest,
        reason: TransportReason,
        room: impl FnOnce(&[Entry]) -> u64,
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
        let keep = KEEP_RECENT_TOKENS.min(room(&entries) / 2);
        let Some((old, recent)) =
            find_cut(&entries, keep).and_then(|at| entries.split_at_checked(at))
        else {
            return Ok(false);
        };
        let Some(cut) = recent.first().map(|entry| entry.place) else {
            return Ok(false);
        };
        let summary = summarize(provider, request, &conversation(old)).await;
        if let Some(summary) = &summary {
            // The provider charged for the call whether or not its text is kept.
            for (route, usage) in &summary.charges {
                self.charge(request, route.clone(), usage.clone()).await;
            }
        }
        check_snapshot(ledger, &snapshot)?;
        let Some(mut gist) = summary.and_then(|s| s.text) else {
            self.check_saved_snapshot(ledger, &snapshot).await?;
            self.audit
                .compacted(reason, &snapshot, None, &self.images.borrow());
            return Ok(false);
        };
        let ids = self
            .images
            .borrow()
            .references(|place| is_folded(place, cut))
            .join(", ");
        if !ids.is_empty() {
            gist.push_str(&format!("\n\nImage IDs (not shown): {ids}"));
        }
        self.save_summary(ledger, request, cut, gist, &snapshot, reason)
            .await?;
        self.audit.compacted(
            reason,
            &snapshot,
            Some(&ledger.snapshot()),
            &self.images.borrow(),
        );
        Ok(true)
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

    fn cut_place(entries: &[Entry], keep: u64) -> Option<(u64, u64)> {
        let place = entries.get(find_cut(entries, keep)?)?.place;
        Some((place.turn, place.iteration))
    }

    #[test]
    fn a_cut_never_separates_a_call_from_its_result() {
        let entries = two_turns();
        for keep in 1..=500 {
            if let Some(cut) = find_cut(&entries, keep) {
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
            assert_eq!(is_folded(Scope { turn, iteration }, cut), folded);
        }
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
