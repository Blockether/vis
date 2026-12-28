//! Price both ledger views of the same replay. Only a later provider sample measures net change.
use super::*;
use crate::store::{
    ImageReplay,
    folds::{Entry, Prior},
};
use std::{
    cmp,
    ops::Range,
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
};
use vis_contract::{
    context::Utilization,
    usage::{ContextPressure, FoldEvent, FoldKind, FoldOutcome, StoredHealth},
};
use vis_engine::{
    fold::{FoldSnapshot, Scope, TransportReason},
    request_health::estimate_input,
    transcript::{fold_message, project_mixed_folds},
};

struct Replay {
    raw: Arc<canonical::CanonicalRequest>,
    prior: Option<Prior>,
    turn: u64,
    /// The step that this request asks for.
    iteration: u64,
    spans: Vec<(u64, Range<usize>)>,
}

/// A message that opens or steers a turn.
fn is_request(message: &Message) -> bool {
    matches!(
        message.parts.kind(),
        Some(MessageKind::UserRequest | MessageKind::CouncilMessage)
    )
}

impl Replay {
    /// The conversation as the model sees it, without the system prompt.
    fn entries(&self, ledger: &FoldSnapshot) -> Vec<Entry> {
        let visible = ledger.visibility();
        let mut shown = vec![false; ledger.intents().len()];
        let mut entries = self
            .prior
            .as_ref()
            .map_or_else(Vec::new, |prior| prior.entries(&visible, &mut shown));
        let messages = &self.raw.messages;
        let place = |iteration| Scope {
            turn: self.turn,
            iteration,
        };
        let first = self
            .spans
            .first()
            .map_or(messages.len(), |(_, span)| span.start);
        // Without prior turns, a child has messages of its parent there. Only the last request
        // is its own.
        let start = self.prior.as_ref().map_or_else(
            || {
                let base = messages.get(..first).unwrap_or_default();
                base.iter().rposition(is_request).unwrap_or(first)
            },
            |prior| prior.start.saturating_add(prior.count),
        );
        let request = messages.get(start..first).unwrap_or_default();
        entries.extend(request.iter().enumerate().map(|(offset, message)| Entry {
            message: message.clone(),
            place: place(0),
            is_start: offset == 0,
        }));
        for (iteration, span) in &self.spans {
            let place = place(*iteration);
            let is_visible = visible.owner_index(self.turn, Some(place)).is_none();
            let step = messages.get(span.clone()).unwrap_or_default();
            entries.extend(step.iter().enumerate().map(|(offset, message)| Entry {
                message: message.clone(),
                place,
                is_start: is_visible && offset == 0,
            }));
        }
        if let Some((_, last)) = self.spans.last() {
            let input = messages.get(last.end..).unwrap_or_default();
            entries.extend(input.iter().map(|message| Entry {
                message: message.clone(),
                place: place(self.iteration),
                is_start: is_request(message),
            }));
        }
        entries
    }

    fn price(&self, ledger: &FoldSnapshot, images: &ImageReplay) -> Option<u64> {
        let visible = ledger.visibility();
        let mut shown = self.prior.as_ref().map_or_else(
            || vec![false; ledger.intents().len()],
            |p| p.shown(&visible),
        );
        let mut request = self.raw.as_ref().clone();
        let messages = &mut request.messages;
        let mut cursor = 0;
        let mut projected = Vec::new();
        for (iteration, span) in &self.spans {
            projected.extend_from_slice(messages.get(cursor..span.start)?);
            let scope = Scope {
                turn: self.turn,
                iteration: *iteration,
            };
            if let Some(owner) = visible.owner_index(self.turn, Some(scope)) {
                // A fold replaces the calls of the step, not the words of the user.
                let words = messages.get(span.clone())?.iter();
                projected.extend(
                    words
                        .filter(|m| m.parts.kind() == Some(MessageKind::UserRequest))
                        .cloned(),
                );
                if !std::mem::replace(shown.get_mut(owner)?, true)
                    && let Some(message) = fold_message(ledger.intents().get(owner)?)
                {
                    projected.push(message);
                }
            } else {
                projected.extend_from_slice(messages.get(span.clone())?);
            }
            cursor = span.end;
        }
        projected.extend_from_slice(messages.get(cursor..)?);
        if let Some((_, span)) = self.spans.first() {
            project_mixed_folds(projected.get_mut(span.start..)?, &visible, &shown);
        }
        *messages = projected;
        if let Some(prior) = &self.prior {
            prior.project(messages, &visible);
        }
        Some(estimate_input(&request).saturating_add(images.extra(&request.messages)))
    }
}

#[derive(Default)]
pub(crate) struct FoldAudit {
    replay: Lock<Option<Replay>>,
    pub(super) images: Lock<ImageReplay>,
    measured: Lock<Option<u64>>,
    cap: AtomicU64,
    pub(super) hint: AtomicBool,
    pending: Lock<Vec<FoldEvent>>,
}

fn pressure(input: Option<u64>, cap: u64) -> Option<ContextPressure> {
    let used = u128::from(input?);
    let cap = u128::from(cap);
    if cap == 0 {
        return None;
    }
    Some(if used >= cap {
        ContextPressure::Required
    } else if used * 10 >= cap * 9 {
        ContextPressure::Urgent
    } else if used * 4 >= cap * 3 {
        ContextPressure::Advisory
    } else {
        ContextPressure::Normal
    })
}

impl FoldAudit {
    pub(super) fn start(&self, view: Option<&Utilization>) {
        let tokens = view.and_then(|view| view.latest_measured_input_tokens);
        self.measured.set(tokens.filter(|n| *n > 0));
        self.hint.store(false, Ordering::SeqCst);
    }

    pub(super) fn capture(
        &self,
        policy: &TurnPolicy,
        request: &driver::CallRequest,
        spans: Vec<(u64, Range<usize>)>,
    ) {
        self.replay.replace(Some(Replay {
            raw: request.request.clone(),
            prior: policy.prior.clone(),
            turn: policy.turn_position,
            iteration: request.iteration,
            spans,
        }));
        self.cap.store(
            policy
                .context_budget(request, request.route.as_ref())
                .auto_compress_above,
            Ordering::SeqCst,
        );
    }

    pub(super) fn clear_replay(&self) {
        self.replay.take();
        self.images.take();
    }

    fn record(
        &self,
        kind: FoldKind,
        outcome: FoldOutcome,
        ledger: &FoldSnapshot,
        prices: Option<(u64, u64)>,
    ) {
        let measured = self.measured.get();
        let cap = self.cap.load(Ordering::SeqCst);
        let unavailable = match outcome {
            FoldOutcome::Rejected => "selection rejected",
            FoldOutcome::Unchanged => "no change",
            FoldOutcome::Applied => "no replay projection",
        };
        self.pending.lock().push(FoldEvent {
            fold_kind: kind,
            outcome,
            fold_revision: ledger.committed_head().map_or(ledger.revision(), |h| h.0),
            before_input_tokens: measured,
            budget_tokens: cap,
            hint_before: pressure(measured, cap),
            hint_emitted_before: self.hint.load(Ordering::SeqCst),
            estimated_before_input_tokens: prices.map(|(before, _)| before),
            estimated_after_input_tokens: prices.map(|(_, after)| after),
            estimated_reduction_tokens: prices
                .and_then(|(before, after)| before.checked_signed_diff(after)),
            estimate_unavailable: prices.is_none().then(|| unavailable.into()),
            after_input_tokens: None,
            measured_delta_tokens: None,
            hint_after: None,
            hint_emitted: false,
            reusable_prefix_tokens: None,
            cache_read_tokens: None,
        });
    }

    /// The conversation of the pending request, for a compaction.
    pub(super) fn entries(&self, ledger: &FoldSnapshot) -> Vec<Entry> {
        self.replay
            .lock()
            .as_ref()
            .map_or_else(Vec::new, |replay| replay.entries(ledger))
    }

    /// Record what a compaction did. `after` is the saved ledger, if the summary was good.
    pub(super) fn compacted(
        &self,
        reason: TransportReason,
        before: &FoldSnapshot,
        after: Option<&FoldSnapshot>,
        images: &ImageReplay,
    ) {
        let kind = match reason {
            TransportReason::OperatingBudget => FoldKind::Proactive,
            TransportReason::Overflow => FoldKind::Emergency,
        };
        let prices = self.replay.lock().as_ref().and_then(|replay| {
            let old = replay.price(before, images)?;
            Some((
                old,
                after.map_or(Some(old), |after| replay.price(after, images))?,
            ))
        });
        let outcome = if after.is_some() {
            FoldOutcome::Applied
        } else {
            FoldOutcome::Unchanged
        };
        self.record(kind, outcome, after.unwrap_or(before), prices);
    }

    pub(crate) fn rejected(&self, ledger: &FoldSnapshot) {
        self.record(FoldKind::Manual, FoldOutcome::Rejected, ledger, None);
    }

    pub(crate) fn manual(&self, before: &FoldSnapshot, after: &FoldSnapshot, receipt: &mut String) {
        if after.is_empty() {
            self.record(FoldKind::Manual, FoldOutcome::Unchanged, before, None);
            return;
        }
        let images = self.images.lock();
        let prices = self
            .replay
            .lock()
            .as_ref()
            .and_then(|r| Some((r.price(before, &images)?, r.price(after, &images)?)));
        self.record(FoldKind::Manual, FoldOutcome::Applied, after, prices);
        if let Some((old, new)) = prices {
            let delta = match old.cmp(&new) {
                cmp::Ordering::Greater => format!("reduction {}", old.abs_diff(new)),
                cmp::Ordering::Less => format!("growth {}", new.abs_diff(old)),
                cmp::Ordering::Equal => "no reduction".into(),
            };
            receipt.push_str(&format!(
                " · estimated {delta} tokens ({old} → {new}, before receipt)"
            ));
        } else {
            receipt.push_str(" · estimate unavailable: no replay projection");
        }
        if let Some(input) = self.measured.get() {
            receipt.push_str(&format!(" · last measured input {input}"));
        }
        if self.cap.load(Ordering::SeqCst) > 0 {
            receipt.push_str(&format!(" · budget {}", self.cap.load(Ordering::SeqCst)));
        }
    }

    pub(super) fn settle(
        &self,
        health: &mut StoredHealth,
        tokens: Option<&canonical::Usage>,
        cap: u64,
        cache: Option<(i64, &str)>,
    ) {
        let measured = tokens.map(|u| u.input).filter(|n| *n > 0);
        self.measured.set(measured);
        self.cap.store(cap, Ordering::SeqCst);
        let mut events = self.pending.take();
        for event in &mut events {
            event.after_input_tokens = measured;
            event.measured_delta_tokens = measured
                .zip(event.before_input_tokens)
                .and_then(|(after, before)| after.checked_signed_diff(before));
            event.hint_after = pressure(measured, cap);
            event.hint_emitted = self.hint.load(Ordering::SeqCst);
            event.reusable_prefix_tokens = cache.map(|c| c.0);
            event.cache_read_tokens = tokens.map(|u| u.cache_read);
        }
        health.fold_events = events;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use canonical::{CanonicalRequest, Role};
    use std::sync::atomic::Ordering;
    use vis_engine::{fold::Intent, transcript::text_message};

    fn snapshot(gist: &str) -> FoldSnapshot {
        FoldSnapshot::new(
            1,
            vec![Intent {
                compaction: None,
                issued_turn: 2,
                issued_iteration: Some(2),
                gist: Some(gist.into()),
                scopes: ["t2/i1".into()].into(),
                turns: [1].into(),
            }],
        )
    }

    #[test]
    fn no_usage_cannot_charge_an_unchanged_fold_to_a_later_request() {
        let audit = FoldAudit::default();
        let mut receipt = "No change".to_string();
        audit.manual(&snapshot("first"), &FoldSnapshot::default(), &mut receipt);
        assert_eq!(receipt, "No change");
        let mut health = StoredHealth::default();
        audit.settle(&mut health, None, 1000, None);
        let event = &health.fold_events[0];
        assert_eq!(event.outcome, FoldOutcome::Unchanged);
        assert_eq!(event.after_input_tokens, None);
        assert!(audit.pending.lock().is_empty());
    }

    #[test]
    fn carried_prefix_and_current_pair_share_one_replacement_and_one_measurement() {
        let prefix = text_message(Role::System, "system");
        let prior = text_message(Role::User, "history".repeat(500));
        let tail = text_message(Role::User, "keep");
        let raw = Arc::new(CanonicalRequest {
            messages: vec![
                prefix.clone(),
                prior.clone(),
                text_message(Role::Assistant, "call"),
                text_message(Role::User, "result".repeat(500)),
                tail.clone(),
            ],
            ..Default::default()
        });
        let mut history = crate::store::folds::History::default();
        history.messages.push(prior);
        history.turns.push((1, 0..1));
        let audit = FoldAudit::default();
        audit.replay.replace(Some(Replay {
            raw: raw.clone(),
            prior: Some(Prior {
                start: 1,
                count: 1,
                history: Arc::new(history),
            }),
            turn: 2,
            iteration: 2,
            spans: vec![(1, 2..4)],
        }));
        audit.measured.set(Some(980));
        audit.cap.store(1000, Ordering::SeqCst);
        let first = snapshot("done");
        let expected = CanonicalRequest {
            messages: vec![prefix, fold_message(&first.intents()[0]).unwrap(), tail],
            ..Default::default()
        };
        let mut receipt = String::new();
        audit.manual(&FoldSnapshot::default(), &first, &mut receipt);
        assert!(receipt.contains("estimated reduction"));
        assert!(receipt.contains("last measured input 980"));
        assert_eq!(raw.messages.len(), 5);
        let mut health = StoredHealth::default();
        audit.settle(
            &mut health,
            Some(&canonical::Usage {
                input: 250,
                cache_read: 80,
                ..Default::default()
            }),
            1000,
            Some((80, "rewrite")),
        );
        let event = &health.fold_events[0];
        let priced = |request| Some(estimate_input(request));
        assert_eq!(event.estimated_before_input_tokens, priced(&raw));
        assert_eq!(event.estimated_after_input_tokens, priced(&expected));
        assert_eq!(event.measured_delta_tokens, Some(-730));
        assert_eq!(event.hint_after, Some(ContextPressure::Normal));
        assert_eq!(event.reusable_prefix_tokens, Some(80));
        let mut replacement = String::new();
        audit.manual(&first, &snapshot(&"larger".repeat(300)), &mut replacement);
        assert!(replacement.contains("estimated growth"));
        let reduction = audit.pending.lock()[0].estimated_reduction_tokens;
        assert!(reduction.is_some_and(|tokens| tokens < 0));
    }
}
