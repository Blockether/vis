//! Model-facing pressure uses the newest provider measurement for this session.
use super::*;
use std::collections::BTreeSet;
use vis_engine::{
    context::{self, Budget, Limits, Utilization},
    fold::{Intent, Scope},
};

/// A count belongs to the fold revision sent, never to the next projection.
#[derive(Clone, Copy, Default)]
pub(super) struct Measurement {
    tokens: Option<u64>,
    revision: Option<u64>,
    stale: bool,
    consumed: bool,
    sent_revision: Option<u64>,
}

impl Measurement {
    fn compaction_limit(self, revision: u64, cap: u64) -> Option<u64> {
        (self.fresh_tokens(Some(revision))? >= cap).then_some(cap)
    }

    fn fresh_tokens(self, revision: Option<u64>) -> Option<u64> {
        if self.consumed || self.stale || self.revision != revision {
            return None;
        }
        self.tokens
    }

    /// Use a reading once. A reply with no usage cannot renew it.
    fn sent(&mut self, revision: Option<u64>, attempt: usize) -> Option<u64> {
        self.sent_revision = revision;
        let tokens = (attempt == 0)
            .then(|| self.fresh_tokens(revision))
            .flatten();
        self.consumed = true;
        tokens
    }

    pub(super) fn load(view: Option<Value>, revision: Option<u64>) -> Self {
        let Some(view) = view else {
            return Self {
                revision,
                ..Default::default()
            };
        };
        Self {
            tokens: view
                .get("latest_measured_input_tokens")
                .and_then(Value::as_u64)
                .filter(|n| *n > 0),
            revision,
            stale: view
                .get("stale")
                .and_then(Value::as_bool)
                .unwrap_or_default(),
            ..Default::default()
        }
    }
}

impl TurnPolicy {
    pub(super) fn compaction_limit(&self, request: &driver::CallRequest) -> Option<u64> {
        let revision = self.revision()?;
        let budget = self.context_budget(request, request.route.as_ref());
        self.measured
            .get()
            .compaction_limit(revision, budget.auto_compress_above)
    }

    fn revision(&self) -> Option<u64> {
        self.folds.as_ref().map(|f| f.revision())
    }

    fn awaiting_measurement(&self) -> bool {
        let last = self.measured.get();
        last.stale || last.revision != self.revision()
    }

    pub(super) fn before_fold_input(&self) -> Option<u64> {
        self.measured
            .get()
            .tokens
            .filter(|_| self.awaiting_measurement())
    }

    /// Only the provider knows the final route, prepared prompt and counter.
    pub(super) fn projection(&self, run: &Run) -> Option<driver::InputObserver> {
        if !self.awaiting_measurement() {
            return None;
        }
        let store = self.host.0.store.clone();
        let run = run.clone();
        Some(Rc::new(move |tokens| {
            let store = store.clone();
            let run = run.clone();
            Box::pin(async move {
                store
                    .project_input(run, tokens)
                    .await
                    .unwrap_or_else(|error| store_warning("cache projected input", error));
            })
        }))
    }

    pub(super) fn context_budget(
        &self,
        request: &driver::CallRequest,
        route: Option<&canonical::Route>,
    ) -> Budget {
        context::context_budget(
            route.map_or(request.request.model.as_str(), |route| route.model.as_str()),
            Limits {
                routed: route.and_then(|route| self.host.0.factories.input_limit(route, request)),
                caller: request
                    .extra_body
                    .as_ref()
                    .and_then(|body| body.get("max_context_tokens")),
                ..Default::default()
            },
        )
    }

    fn pressure(
        &self,
        budget: Budget,
        measured: u64,
        request: &driver::CallRequest,
    ) -> Utilization {
        context::utilization(budget, Some(measured), self.runtime.is_some(), || {
            let folds = self.folds.as_ref().map(|folds| folds.borrow());
            let ledger = folds.as_deref().map(Vec::as_slice).unwrap_or_default();
            let prior = self
                .prior
                .iter()
                .flat_map(|p| p.history.turns.iter().map(|(turn, _)| *turn));
            let steps = request.request.messages.iter().filter_map(|message| {
                let parts = &message.parts;
                let (turn, iteration) = parts.result_scope()?;
                (!parts.protected_step()
                    && (turn < self.turn_position || iteration < request.iteration))
                    .then_some(Scope { turn, iteration })
            });
            let key = fold_key(self.turn_position, prior, steps, ledger)?;
            Some(self.runtime.as_ref()?.fold_call(&key))
        })
    }

    pub(super) async fn record_pressure(
        &self,
        request: &driver::CallRequest,
        budget: Budget,
        measured: u64,
    ) {
        let revision = self.revision();
        if measured == 0 || self.measured.get().sent_revision != revision {
            return;
        }
        let measurement = json!({
            "latest_measured_input_tokens": measured,
            "model_input_limit": budget.model_input_limit,
            "auto_compress_above": budget.auto_compress_above,
        });
        match self
            .host
            .0
            .store
            .save_pressure(request.run.clone(), measurement)
            .await
        {
            Ok(true) => self.measured.set(Measurement {
                tokens: Some(measured),
                revision,
                ..Default::default()
            }),
            Ok(false) => self.measured.set(Measurement::default()),
            Err(error) => {
                self.measured.set(Measurement::default());
                store_warning("save session utilization", error);
            }
        }
    }

    pub(super) fn project_pressure(&self, request: &mut driver::CallRequest) {
        let mut sample = self.measured.get();
        let tokens = sample.sent(self.revision(), request.attempt);
        self.measured.set(sample);
        let Some(measured) = tokens else {
            return;
        };
        let budget = self.context_budget(request, request.route.as_ref());
        if let Some(hint) = self.pressure(budget, measured, request).hint {
            request
                .request_mut()
                .messages
                .push(text_message(Role::User, hint).with_kind(MessageKind::PressureHint));
        }
    }
}

/// Prefer current work to keep the shared history prefix intact. A gist, a
/// receipt or a gap ends a range; never rely on implicit open endpoints.
fn fold_key(
    turn: u64,
    prior: impl Iterator<Item = u64>,
    steps: impl Iterator<Item = Scope>,
    ledger: &[Intent],
) -> Option<String> {
    let mut blocked_steps = BTreeSet::new();
    let mut blocked_turns = BTreeSet::new();
    let mut whole = BTreeSet::new();
    for intent in ledger {
        whole.extend(intent.turns.iter().copied());
        blocked_steps.extend(intent.scopes.iter().filter_map(|s| Scope::parse(s)));
        if let Some(iteration) = intent.issued_iteration {
            blocked_steps.insert(Scope {
                turn: intent.issued_turn,
                iteration,
            });
        }
    }
    blocked_turns.extend(whole.iter().copied());
    blocked_turns.extend(blocked_steps.iter().map(|scope| scope.turn));
    let prior: BTreeSet<_> = prior.filter(|&t| t > 0 && t < turn).collect();
    let steps: BTreeSet<_> = steps
        .filter(|s| {
            s.iteration > 0
                && (s.turn == turn || prior.contains(&s.turn))
                && !whole.contains(&s.turn)
                && !blocked_steps.contains(s)
        })
        .collect();
    let step_key = |turn| {
        let span = Scope { turn, iteration: 1 }..=Scope {
            turn,
            iteration: u64::MAX,
        };
        widest_range(steps.range(span).map(|s| s.iteration)).map(|(first, last)| {
            if first == last {
                format!("t{turn}/i{first}")
            } else {
                format!("t{turn}/i{first}-i{last}")
            }
        })
    };
    // Old settled turns hold most of the context. Recent steps free little, so
    // suggesting them first loops: fold, regrow, warn again (Revamp session, t7).
    let next = vis_engine::fold::folded_turn_prefix(ledger).saturating_add(1);
    if let Some((first, last)) = widest_range(prior.difference(&blocked_turns).copied())
        && first == next
    {
        return Some(if first == last {
            format!("t{first}")
        } else {
            format!("t{first}-t{last}")
        });
    }
    if let Some(key) = step_key(turn) {
        return Some(key);
    }
    if let Some((first, last)) = widest_range(prior.difference(&blocked_turns).copied()) {
        return Some(if first == last {
            format!("t{first}")
        } else {
            format!("t{first}-t{last}")
        });
    }
    // Partially folded turns may still have useful tool results beside a gist.
    step_key(steps.last()?.turn)
}

/// Pick the broadest contiguous range of sorted keys; keep more prefix on ties.
fn widest_range(mut ascending: impl Iterator<Item = u64>) -> Option<(u64, u64)> {
    let first = ascending.next()?;
    let mut run = (first, first);
    let mut best = run;
    for next in ascending {
        if run.1.checked_add(1) == Some(next) {
            run.1 = next;
        } else {
            run = (next, next);
        }
        if run.1 - run.0 >= best.1 - best.0 {
            best = run;
        }
    }
    Some(best)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_engine::fold::Intent;

    #[test]
    fn compact_only_at_the_cap_with_fresh_provider_input() {
        let sample = |tokens, stale| {
            Measurement::load(
                Some(json!({
                    "latest_measured_input_tokens": tokens,
                    "projected_input_tokens": 200,
                    "stale": stale,
                })),
                Some(7),
            )
        };
        assert_eq!(sample(0, false).compaction_limit(7, 90), None);
        assert_eq!(sample(89, false).compaction_limit(7, 90), None);
        assert_eq!(sample(90, false).compaction_limit(7, 90), Some(90));
        assert_eq!(sample(100, false).compaction_limit(7, 90), Some(90));
        assert_eq!(sample(100, true).compaction_limit(7, 90), None);
        assert_eq!(sample(100, false).compaction_limit(8, 90), None);
    }

    #[test]
    fn only_a_fresh_sample_can_drive_the_first_send() {
        let mut sample =
            Measurement::load(Some(json!({"latest_measured_input_tokens": 90})), Some(7));
        assert_eq!(sample.sent(Some(7), 0), Some(90));
        assert_eq!(sample.sent(Some(7), 1), None);
        assert_eq!(sample.sent(Some(7), 0), None, "no new provider sample");
        assert_eq!(sample.compaction_limit(7, 90), None);
        assert_eq!(sample.tokens, Some(90), "keep the before-fold reading");
    }

    fn scopes(turn: u64, iterations: impl IntoIterator<Item = u64>) -> impl Iterator<Item = Scope> {
        iterations
            .into_iter()
            .map(move |iteration| Scope { turn, iteration })
    }

    #[test]
    fn recommends_broad_explicit_scopes_without_crossing_history_gaps() {
        assert_eq!(
            fold_key(12, [1, 2, 3, 10].into_iter(), std::iter::empty(), &[]).as_deref(),
            Some("t1-t3")
        );
        assert_eq!(
            fold_key(12, [1, 2, 3, 10].into_iter(), scopes(12, [1, 2, 4, 5]), &[]).as_deref(),
            Some("t1-t3"),
            "old unfolded turns come before recent steps"
        );
        assert_eq!(
            fold_key(12, [10].into_iter(), scopes(12, [1, 2, 4, 5]), &[]).as_deref(),
            Some("t12/i4-i5"),
            "without an unfolded prefix, fold settled current work"
        );
    }

    #[test]
    fn prefer_a_whole_unfolded_prefix_over_one_recent_step() {
        let saved: Intent = serde_json::from_value(json!({
            "issued_turn":4,"issued_iteration":1,"turns":[1],"scopes":[]
        }))
        .unwrap();
        assert_eq!(
            fold_key(5, 1..5, scopes(5, [1]), &[saved]).as_deref(),
            Some("t2-t3")
        );
    }

    #[test]
    fn do_not_fold_the_fold_receipt() {
        let saved: Intent = serde_json::from_value(json!({
            "issued_turn":29,"issued_iteration":2,"turns":[24],"scopes":[]
        }))
        .unwrap();
        let ledger = &[saved];
        assert_eq!(
            fold_key(29, [24].into_iter(), scopes(29, [2]), ledger),
            None
        );
        assert_eq!(
            fold_key(29, [24].into_iter(), scopes(29, 1..=5), ledger).as_deref(),
            Some("t29/i3-i5")
        );
        assert_eq!(
            fold_key(30, [24, 29].into_iter(), scopes(29, [1, 2]), ledger).as_deref(),
            Some("t29/i1"),
            "protect receipts in previous turns too"
        );
    }

    #[test]
    fn recommends_only_settled_work_outside_saved_folds() {
        let saved = Intent {
            compaction: None,
            issued_turn: 4,
            issued_iteration: None,
            gist: Some("keep".into()),
            scopes: ["t2/i1".into(), "t4/i3".into()].into_iter().collect(),
            turns: [1].into_iter().collect(),
        };
        let empty = std::iter::empty;
        let ledger = std::slice::from_ref(&saved);
        assert_eq!(fold_key(1, std::iter::empty(), empty(), &[]), None);
        assert_eq!(
            fold_key(4, [1, 2, 3].into_iter(), scopes(4, 1..=5), ledger).as_deref(),
            Some("t4/i4-i5")
        );
        assert_eq!(
            fold_key(4, [1, 2, 3].into_iter(), scopes(4, 1..=3), ledger).as_deref(),
            Some("t4/i1-i2")
        );
        assert_eq!(
            fold_key(4, [1, 2, 3].into_iter(), empty(), ledger).as_deref(),
            Some("t3")
        );
        assert_eq!(
            fold_key(4, [1, 2].into_iter(), scopes(2, 1..=4), ledger).as_deref(),
            Some("t2/i2-i4")
        );
        assert_eq!(fold_key(4, [1, 2].into_iter(), empty(), ledger), None);
    }
}
