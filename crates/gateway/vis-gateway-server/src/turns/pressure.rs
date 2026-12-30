//! Model-facing pressure uses the newest provider measurement for this session.
use super::*;
use std::collections::{BTreeMap, BTreeSet};
use vis_contract::context::Utilization;
use vis_engine::{
    context::{self, Budget, Limits},
    fold::{Intent, Scope, receipt_scope},
};

/// A count belongs to the fold revision sent, never to the next projection.
#[derive(Clone, Copy, Default)]
pub(super) struct Measurement {
    tokens: Option<u64>,
    revision: Option<u64>,
    stale: bool,
    consumed: bool,
    sent_revision: Option<u64>,
    budget: Option<Budget>,
    /// The size above which Vis summarizes, as it was at the last reading.
    cap: Option<u64>,
    low_yield: u8,
    compaction: Compaction,
}

/// Whether a compaction can bring the count under the cap.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Compaction {
    #[default]
    Useful,
    /// The first count after a compaction was still over the cap. Another one cannot help.
    Futile,
}

impl Measurement {
    fn broaden(self, budget: Budget) -> bool {
        self.low_yield >= 2 && self.budget == Some(budget)
    }

    fn compaction_limit(self, revision: u64, cap: u64) -> Option<u64> {
        (self.compaction == Compaction::Useful && self.fresh_tokens(Some(revision))? >= cap)
            .then_some(cap)
    }

    pub(super) fn tokens(self) -> Option<u64> {
        self.tokens
    }

    fn fresh_tokens(self, revision: Option<u64>) -> Option<u64> {
        if self.consumed || self.stale || self.revision != revision {
            return None;
        }
        self.tokens
    }

    /// Use a reading once. A reply with no usage cannot renew it.
    fn sent(&mut self, revision: Option<u64>, attempt: usize) -> Option<u64> {
        if self.consumed || attempt != 0 {
            self.budget = None;
            self.low_yield = 0;
        }
        self.sent_revision = revision;
        let tokens = (attempt == 0)
            .then(|| self.fresh_tokens(revision))
            .flatten();
        self.consumed = true;
        tokens
    }

    // Compare successive provider inputs, not estimated savings. New work and
    // receipts also count toward the room left after a manual fold.
    fn observed(self, tokens: u64, revision: Option<u64>, budget: Budget, manual: bool) -> Self {
        let cap = budget.auto_compress_above;
        let mut next = Self {
            tokens: Some(tokens),
            revision,
            budget: Some(budget),
            cap: Some(cap),
            ..Self::default()
        };
        let is_futile = if self.revision == revision {
            self.compaction == Compaction::Futile && self.budget == Some(budget)
        } else {
            self.revision.is_some() && !manual && tokens >= cap
        };
        if is_futile {
            next.compaction = Compaction::Futile;
        }
        if self.stale
            || self.budget != Some(budget)
            || cap == 0
            || tokens < cap.saturating_sub(cap / 4)
        {
            return next;
        }
        if self.revision == revision {
            next.low_yield = self.low_yield;
        } else if manual
            && self.tokens.is_some_and(|before| {
                before >= cap.saturating_sub(cap / 4)
                    && before.saturating_sub(tokens) < cap.div_ceil(100)
            })
        {
            next.low_yield = self.low_yield.saturating_add(1);
        }
        next
    }

    pub(super) fn load(view: Option<Utilization>, revision: Option<u64>) -> Self {
        let view = view.unwrap_or_default();
        Self {
            tokens: view.latest_measured_input_tokens.filter(|n| *n > 0),
            revision,
            cap: view.auto_compress_above,
            stale: view.stale.unwrap_or_default(),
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

    /// The last measured input and its budget, unless a fold changed the context since then.
    pub(super) fn context_size(&self) -> Option<(u64, Option<u64>)> {
        let last = self.measured.get();
        let tokens = last.tokens.filter(|_| !self.awaiting_measurement())?;
        Some((tokens, last.cap.filter(|cap| *cap > 0)))
    }

    pub(super) fn before_fold_input(&self) -> Option<u64> {
        self.measured
            .get()
            .tokens
            .filter(|_| self.awaiting_measurement())
    }

    /// Only the provider knows the final route, prepared prompt and counter.
    pub(super) fn projection(&self, run: &Run) -> Option<driver::InputObserver> {
        if self.shared || !self.awaiting_measurement() {
            return None;
        }
        let store = self.host.0.store.clone();
        let run = run.clone();
        Some(Arc::new(move |tokens| {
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
        /// The limit that a caller put in the free fields of the request.
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Caller {
            max_context_tokens: Option<Value>,
        }
        let body = request.extra_body.as_ref();
        let caller = body.and_then(|body| foreign::view::<Caller>(body).max_context_tokens);
        context::context_budget(
            route.map_or(request.request.model.as_str(), |route| route.model.as_str()),
            Limits {
                routed: route.and_then(|route| self.host.0.factories.input_limit(route, request)),
                caller: caller.as_ref(),
                ..Default::default()
            },
        )
    }

    fn pressure_hint(
        &self,
        budget: Budget,
        measured: u64,
        request: &driver::CallRequest,
    ) -> Option<String> {
        context::pressure_hint(measured, budget, || {
            let folds = self.folds.as_ref().map(|folds| folds.snapshot());
            let ledger = folds
                .as_ref()
                .map(|folds| folds.intents())
                .unwrap_or_default();
            let prior = self
                .prior
                .iter()
                .flat_map(|p| p.history.turns.iter().map(|(turn, _)| *turn));
            let steps = request.request.messages.iter().filter_map(|message| {
                let parts = &message.parts;
                let (turn, iteration) = parts.result_scope()?;
                if parts.protected_step()
                    || (turn == self.turn_position && iteration >= request.iteration)
                {
                    return None;
                }
                let bytes = parts
                    .iter()
                    .filter_map(|part| match &part.content {
                        canonical::Content::ToolResult { text, .. } => Some(text.len()),
                        _ => None,
                    })
                    .sum();
                Some((Scope { turn, iteration }, bytes))
            });
            let sample = self.measured.get();
            let broaden = sample.broaden(budget);
            let key = fold_key(self.turn_position, prior, steps, ledger, broaden)?;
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
        if self.shared || measured == 0 || self.measured.get().sent_revision != revision {
            return;
        }
        let measurement = Utilization {
            latest_measured_input_tokens: Some(measured),
            model_input_limit: Some(budget.model_input_limit),
            auto_compress_above: Some(budget.auto_compress_above),
            ..Utilization::default()
        };
        match self
            .host
            .0
            .store
            .save_pressure(request.run.clone(), measurement)
            .await
        {
            Ok(true) => {
                let manual = self.folds.as_ref().is_some_and(|ledger| {
                    ledger
                        .snapshot()
                        .intents()
                        .last()
                        .is_some_and(|intent| intent.compaction.is_none())
                });
                self.measured.set(
                    self.measured
                        .get()
                        .observed(measured, revision, budget, manual),
                );
            }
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
        if let Some(hint) = self.pressure_hint(budget, measured, request) {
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
    steps: impl Iterator<Item = (Scope, usize)>,
    ledger: &[Intent],
    broaden: bool,
) -> Option<String> {
    let mut blocked_steps = BTreeSet::new();
    let mut blocked_turns = BTreeSet::new();
    let mut whole = BTreeSet::new();
    for intent in ledger {
        whole.extend(intent.turns.iter().copied());
        blocked_steps.extend(intent.scopes.iter().filter_map(|s| Scope::parse(s)));
        blocked_steps.extend(receipt_scope(intent));
    }
    blocked_turns.extend(whole.iter().copied());
    blocked_turns.extend(blocked_steps.iter().map(|scope| scope.turn));
    let prior: BTreeSet<_> = prior.filter(|&t| t > 0 && t < turn).collect();
    let steps: BTreeMap<_, _> = steps
        .filter(|(s, _)| {
            s.iteration > 0
                && (s.turn == turn || prior.contains(&s.turn))
                && !whole.contains(&s.turn)
                && !blocked_steps.contains(s)
        })
        .collect();
    let turns = widest_range(prior.difference(&blocked_turns).copied());
    let turn_key = |(first, last)| {
        if first == last {
            format!("t{first}")
        } else {
            format!("t{first}-t{last}")
        }
    };
    let span = |turn| {
        let range = Scope { turn, iteration: 1 }..=Scope {
            turn,
            iteration: u64::MAX,
        };
        widest_range(steps.range(range).map(|(s, _)| s.iteration))
    };
    let step_key = |turn, (first, last)| {
        if first == last {
            format!("t{turn}/i{first}")
        } else {
            format!("t{turn}/i{first}-i{last}")
        }
    };
    if broaden {
        // Never bridge a gap or reuse a receipt to make the range larger.
        if let Some(range) = turns.filter(|(a, b)| b > a) {
            return Some(turn_key(range));
        }
        let candidates = prior.iter().copied().chain(std::iter::once(turn));
        let best = candidates
            .filter_map(|t| Some((t, span(t)?)))
            .filter(|(_, (a, b))| b > a)
            .max_by_key(|(_, (a, b))| b.saturating_sub(*a));
        if let Some((t, range)) = best {
            return Some(step_key(t, range));
        }
    }
    let current = span(turn);
    // Break ties on visible result bytes, not a prediction of savings. Keep
    // the prefix when the recent range covers at least 80% as much text.
    let comparable = |older| {
        let Some((a, b)) = current else { return false };
        let mut old = steps.iter().filter(|(s, _)| s.turn == older);
        let Some((_, &bytes)) = old.next() else {
            return false;
        };
        if old.next().is_some() || bytes == 0 {
            return false;
        }
        let recent: usize = steps
            .range(Scope { turn, iteration: a }..=Scope { turn, iteration: b })
            .map(|(_, n)| n)
            .sum();
        recent >= bytes.saturating_sub(bytes / 5)
    };
    if broaden {
        // A whole turn with one small result is still a microfold.
        return turns.filter(|&(first, _)| !comparable(first)).map(turn_key);
    }
    let next = vis_engine::fold::folded_turn_prefix(ledger).saturating_add(1);
    if let Some(range @ (first, last)) = turns
        && first == next
        && (first != last || !comparable(first))
    {
        return Some(turn_key(range));
    }
    if let Some(range) = current {
        return Some(step_key(turn, range));
    }
    if let Some(range) = turns {
        return Some(turn_key(range));
    }
    let recent = steps.last_key_value()?.0.turn;
    Some(step_key(recent, span(recent)?))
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
        if run.1.saturating_sub(run.0) >= best.1.saturating_sub(best.0) {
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
                Some(Utilization {
                    latest_measured_input_tokens: Some(tokens),
                    projected_input_tokens: Some(200),
                    stale: Some(stale),
                    ..Utilization::default()
                }),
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
        let mut sample = Measurement::load(
            Some(Utilization {
                latest_measured_input_tokens: Some(90),
                ..Utilization::default()
            }),
            Some(7),
        );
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

    fn fold_key(
        turn: u64,
        prior: impl Iterator<Item = u64>,
        steps: impl Iterator<Item = Scope>,
        ledger: &[Intent],
    ) -> Option<String> {
        super::fold_key(turn, prior, steps.map(|s| (s, 1)), ledger, false)
    }

    #[test]
    fn broadening_skips_a_single_old_result_unless_it_outweighs_recent_work() {
        let ledger: Vec<Intent> = (1..=2)
            .map(|i| {
                serde_json::from_value(json!({
                    "issued_turn": 2, "issued_iteration": i + 3,
                    "turns": [], "scopes": [format!("t2/i{i}")]
                }))
                .unwrap()
            })
            .collect();
        for (old, expected) in [(8, None), (100, None), (8192, Some("t1"))] {
            let steps = scopes(1, [1])
                .chain(scopes(2, 1..=5))
                .zip([old, 95, 95, 95, 95, 95]);
            assert_eq!(
                super::fold_key(2, 1..2, steps, &ledger, true).as_deref(),
                expected,
                "old bytes: {old}"
            );
        }
    }

    #[test]
    fn pressure_guidance_broadens_after_two_low_yield_measurements() {
        let budget = Budget {
            model_input_limit: 1200,
            auto_compress_above: 1000,
        };
        let base = Measurement::default().observed(945, Some(1), budget, false);
        let first = base.observed(936, Some(2), budget, true);
        let second = first.observed(940, Some(3), budget, true);
        let key = |m: Measurement| {
            super::fold_key(
                3,
                [2].into_iter(),
                scopes(3, [7])
                    .chain(scopes(2, [1, 2, 4, 5, 6]))
                    .map(|s| (s, 1)),
                &[],
                m.broaden(budget),
            )
        };
        assert_eq!(key(first).as_deref(), Some("t3/i7"));
        assert_eq!(key(second).as_deref(), Some("t2/i4-i6"));
        assert_eq!(
            super::fold_key(
                3,
                std::iter::empty(),
                scopes(3, [7]).map(|s| (s, 1)),
                &[],
                true
            ),
            None
        );
        assert_eq!(second.observed(930, Some(4), budget, true).low_yield, 0);
        assert_eq!(second.observed(939, Some(4), budget, false).low_yield, 0);
        assert_eq!(second.observed(740, Some(4), budget, true).low_yield, 0);
        assert_eq!(first.observed(940, Some(2), budget, true).low_yield, 1);
        assert!(!second.broaden(Budget {
            auto_compress_above: 1200,
            ..budget
        }));
        let mut retry = second;
        assert_eq!(retry.sent(Some(3), 1), None);
        assert_eq!(retry.low_yield, 0);
    }

    /// Old unfolded turns come first, then settled steps, and never work inside a saved fold.
    #[test]
    fn recommends_the_oldest_settled_work_outside_saved_folds() {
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
        for (old, recent, expected) in [(100, 80, "t2/i156"), (8192, 80, "t1")] {
            let steps = scopes(1, [1]).chain(scopes(2, [156])).zip([old, recent]);
            assert_eq!(
                super::fold_key(2, 1..2, steps, &[], false).as_deref(),
                Some(expected)
            );
        }
        let saved: Intent = serde_json::from_value(json!({
            "issued_turn":4,"issued_iteration":1,"turns":[1],"scopes":[]
        }))
        .unwrap();
        assert_eq!(
            fold_key(5, 1..5, scopes(5, [1]), &[saved]).as_deref(),
            Some("t2-t3")
        );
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
}
