//! Price both ledger views of the same replay. Only a later provider sample measures net change.
use super::*;
use crate::store::{ImageReplay, folds::Prior};
use std::{cmp::Ordering, ops::Range, sync::Arc};
use vis_engine::{
    fold::{FoldSnapshot, Scope},
    request_health::estimate_input,
    transcript::{fold_message, project_mixed_folds},
};

struct Replay {
    raw: Arc<canonical::CanonicalRequest>,
    prior: Option<Prior>,
    turn: u64,
    spans: Vec<(u64, Range<usize>)>,
}

impl Replay {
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
    replay: RefCell<Option<Replay>>,
    pub(super) images: RefCell<ImageReplay>,
    measured: Cell<Option<u64>>,
    cap: Cell<u64>,
    pub(super) hint: Cell<bool>,
    pending: RefCell<Vec<Value>>,
}

fn pressure(input: Option<u64>, cap: u64) -> Option<&'static str> {
    let used = u128::from(input?);
    let cap = u128::from(cap);
    if cap == 0 {
        return None;
    }
    Some(if used >= cap {
        "required"
    } else if used * 10 >= cap * 9 {
        "urgent"
    } else if used * 4 >= cap * 3 {
        "advisory"
    } else {
        "normal"
    })
}

impl FoldAudit {
    pub(super) fn start(&self, view: Option<&Value>) {
        self.measured.set(
            view.and_then(|v| v.get("latest_measured_input_tokens")?.as_u64())
                .filter(|n| *n > 0),
        );
        self.hint.set(false);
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
            spans,
        }));
        self.cap.set(
            policy
                .context_budget(request, request.route.as_ref())
                .auto_compress_above,
        );
    }

    pub(super) fn clear_replay(&self) {
        self.replay.take();
        self.images.take();
    }

    fn record(&self, kind: &str, outcome: &str, ledger: &FoldSnapshot, prices: Option<(u64, u64)>) {
        let measured = self.measured.get();
        let cap = self.cap.get();
        let revision = ledger.committed_head().map_or(ledger.revision(), |h| h.0);
        let mut event = json!({"fold_kind":kind,"outcome":outcome,"fold_revision":revision,
            "before_input_tokens":measured,"budget_tokens":cap,"hint_before":pressure(measured,cap),"hint_emitted_before":self.hint.get()});
        if let Some((before, after)) = prices {
            event["estimated_before_input_tokens"] = json!(before);
            event["estimated_after_input_tokens"] = json!(after);
            event["estimated_reduction_tokens"] = json!(i128::from(before) - i128::from(after));
        } else {
            event["estimate_unavailable"] = json!(match outcome {
                "rejected" => "selection rejected",
                "unchanged" => "no change",
                _ => "no replay projection",
            });
        }
        self.pending.borrow_mut().push(event);
    }

    pub(crate) fn rejected(&self, ledger: &FoldSnapshot) {
        self.record("manual", "rejected", ledger, None);
    }

    pub(crate) fn manual(&self, before: &FoldSnapshot, after: &FoldSnapshot, receipt: &mut String) {
        if after.is_empty() {
            self.record("manual", "unchanged", before, None);
            return;
        }
        let images = self.images.borrow();
        let prices = self
            .replay
            .borrow()
            .as_ref()
            .and_then(|r| Some((r.price(before, &images)?, r.price(after, &images)?)));
        self.record("manual", "applied", after, prices);
        if let Some((old, new)) = prices {
            let delta = match old.cmp(&new) {
                Ordering::Greater => format!("reduction {}", old - new),
                Ordering::Less => format!("growth {}", new - old),
                Ordering::Equal => "no reduction".into(),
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
        if self.cap.get() > 0 {
            receipt.push_str(&format!(" · budget {}", self.cap.get()));
        }
    }

    pub(super) fn settle(
        &self,
        fields: &mut Value,
        tokens: Option<&canonical::Usage>,
        cap: u64,
        cache: Option<(i64, &str)>,
    ) {
        let measured = tokens.map(|u| u.input).filter(|n| *n > 0);
        self.measured.set(measured);
        self.cap.set(cap);
        let mut events = self.pending.take();
        if events.is_empty() {
            return;
        }
        for event in &mut events {
            event["after_input_tokens"] = json!(measured);
            if let Some((before, after)) = event["before_input_tokens"].as_u64().zip(measured) {
                event["measured_delta_tokens"] = json!(i128::from(after) - i128::from(before));
            }
            event["hint_after"] = json!(pressure(measured, cap));
            event["hint_emitted"] = json!(self.hint.get());
            event["reusable_prefix_tokens"] = json!(cache.map(|c| c.0));
            event["cache_read_tokens"] = json!(tokens.map(|u| u.cache_read));
        }
        fields["fold_events"] = Value::Array(events);
    }
}

impl TurnPolicy {
    pub(super) fn audit_compaction(
        &self,
        request: &driver::CallRequest,
        messages: &[Message],
        kind: &str,
        outcome: &str,
    ) {
        let mut projected = request.request.as_ref().clone();
        projected.messages = messages.to_vec();
        let images = self.images.borrow();
        let price = |req: &canonical::CanonicalRequest| {
            estimate_input(req).saturating_add(images.extra(&req.messages))
        };
        let ledger = self
            .folds
            .as_ref()
            .map(|l| l.snapshot())
            .unwrap_or_default();
        self.audit.record(
            kind,
            outcome,
            &ledger,
            Some((price(&request.request), price(&projected))),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use canonical::{CanonicalRequest, Role};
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
        let mut fields = json!({});
        audit.settle(&mut fields, None, 1000, None);
        let event = &fields["fold_events"][0];
        assert_eq!(event["outcome"], "unchanged");
        assert!(event["after_input_tokens"].is_null());
        assert!(audit.pending.borrow().is_empty());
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
            spans: vec![(1, 2..4)],
        }));
        audit.measured.set(Some(980));
        audit.cap.set(1000);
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
        let mut health = json!({});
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
        let event = &health["fold_events"][0];
        assert_eq!(event["estimated_before_input_tokens"], estimate_input(&raw));
        assert_eq!(
            event["estimated_after_input_tokens"],
            estimate_input(&expected)
        );
        assert_eq!(event["measured_delta_tokens"], -730);
        assert_eq!(event["hint_after"], "normal");
        assert_eq!(event["reusable_prefix_tokens"], 80);
        let mut replacement = String::new();
        audit.manual(&first, &snapshot(&"larger".repeat(300)), &mut replacement);
        assert!(replacement.contains("estimated growth"));
        assert!(
            audit.pending.borrow()[0]["estimated_reduction_tokens"]
                .as_i64()
                .unwrap()
                < 0
        );
    }
}
