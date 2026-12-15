//! Model-facing pressure uses the newest provider measurement for this session.
use super::*;
use vis_engine::context::{self, Budget, Limits, Utilization};

/// A count belongs to the fold revision sent, never to the next projection.
#[derive(Clone, Copy, Default)]
pub(super) struct Measurement {
    tokens: Option<u64>,
    revision: Option<u64>,
    stale: bool,
}

impl Measurement {
    fn compaction_limit(self, revision: u64, cap: u64) -> Option<u64> {
        (!self.stale && self.revision == Some(revision) && self.tokens? >= cap).then_some(cap)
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

    fn pressure(&self, budget: Budget, measured: u64, iteration: u64) -> Utilization {
        context::utilization(budget, Some(measured), self.runtime.is_some(), || {
            let folds = self.folds.as_ref().map(|folds| folds.borrow());
            let ledger = folds.as_deref().map(Vec::as_slice).unwrap_or_default();
            let prior = self
                .prior
                .iter()
                .flat_map(|p| p.history.turns.iter().map(|(turn, _)| *turn));
            let key = fold_key(
                self.turn_position,
                iteration.saturating_sub(1),
                prior,
                ledger,
            )?;
            Some(self.runtime.as_ref()?.fold_call(&key))
        })
    }

    pub(super) async fn record_pressure(
        &self,
        request: &driver::CallRequest,
        budget: Budget,
        measured: u64,
    ) {
        if measured == 0 {
            return;
        }
        let revision = self.revision();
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
                stale: false,
            }),
            Ok(false) => self.measured.set(Measurement::default()),
            Err(error) => {
                self.measured.set(Measurement::default());
                store_warning("save session utilization", error);
            }
        }
    }

    pub(super) fn project_pressure(&self, request: &mut driver::CallRequest) {
        let Some(measured) = self.measured.get().tokens else {
            return;
        };
        if self.awaiting_measurement() || request.attempt > 0 {
            return;
        }
        let budget = self.context_budget(request, request.route.as_ref());
        if let Some(hint) = self.pressure(budget, measured, request.iteration).hint {
            request
                .request_mut()
                .messages
                .push(text_message(Role::User, hint));
        }
    }
}

/// Prefer the newest contiguous stretch that can be folded without replacing an earlier gist.
fn fold_key(
    turn: u64,
    settled: u64,
    prior: impl DoubleEndedIterator<Item = u64>,
    ledger: &[vis_engine::fold::Intent],
) -> Option<String> {
    use vis_engine::fold::Scope;
    // The request that produced a fold measured the old replay. Let the model
    // do a batch of work before suggesting another fold, not its own receipt.
    const BATCH: u64 = 4;
    let last_fold = ledger
        .iter()
        .rev()
        .filter(|intent| intent.issued_turn == turn)
        .find_map(|intent| intent.issued_iteration);
    if last_fold.is_some_and(|at| settled.saturating_sub(at) < BATCH) {
        return None;
    }
    let covered = ledger
        .iter()
        .flat_map(|intent| &intent.scopes)
        .filter_map(|s| Scope::parse(s))
        .collect::<std::collections::BTreeSet<_>>();
    let start = last_fold.unwrap_or_default().saturating_add(1);
    let current = (start..=settled).rev().filter(|iteration| {
        !covered.contains(&Scope {
            turn,
            iteration: *iteration,
        })
    });
    if let Some((first, last)) = newest_range(current) {
        return Some(if ledger.is_empty() {
            format!("-t{turn}/i{last}")
        } else if first == last {
            format!("t{turn}/i{last}")
        } else {
            format!("t{turn}/i{first}-i{last}")
        });
    }
    let prior = prior.filter(|&t| {
        t < turn
            && !ledger.iter().any(|intent| intent.turns.contains(&t))
            && !covered.iter().any(|scope| scope.turn == t)
    });
    let (first, last) = newest_range(prior.rev())?;
    Some(if ledger.is_empty() {
        format!("-t{last}")
    } else if first == last {
        format!("t{last}")
    } else {
        format!("t{first}-t{last}")
    })
}

fn newest_range(mut descending: impl Iterator<Item = u64>) -> Option<(u64, u64)> {
    let last = descending.next()?;
    let mut first = last;
    for value in descending {
        if value.checked_add(1) != Some(first) {
            break;
        }
        first = value;
    }
    Some((first, last))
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
    fn do_not_fold_the_fold_receipt() {
        let saved: Intent = serde_json::from_value(json!({
            "issued_turn":29,"issued_iteration":1,"turns":[24],"scopes":[]
        }))
        .unwrap();
        let ledger = &[saved];
        assert_eq!(fold_key(29, 1, [24].into_iter(), ledger), None);
        assert_eq!(
            fold_key(29, 5, [24].into_iter(), ledger).as_deref(),
            Some("t29/i2-i5")
        );
    }

    #[test]
    fn recommends_only_settled_work_outside_saved_folds() {
        let saved = Intent {
            issued_turn: 4,
            issued_iteration: None,
            gist: Some("keep".into()),
            scopes: ["t2/i1".into(), "t4/i3".into()].into_iter().collect(),
            turns: [1].into_iter().collect(),
        };
        let empty = std::iter::empty();
        assert_eq!(fold_key(1, 0, empty, &[]), None);
        assert_eq!(
            fold_key(4, 0, [1, 2].into_iter(), &[]).as_deref(),
            Some("-t2")
        );
        assert_eq!(
            fold_key(4, 3, [1, 2].into_iter(), &[]).as_deref(),
            Some("-t4/i3")
        );
        assert_eq!(
            fold_key(4, 5, [1, 2, 3].into_iter(), std::slice::from_ref(&saved)).as_deref(),
            Some("t4/i4-i5")
        );
        assert_eq!(
            fold_key(4, 3, [1, 2, 3].into_iter(), std::slice::from_ref(&saved)).as_deref(),
            Some("t4/i1-i2")
        );
        assert_eq!(
            fold_key(4, 0, [1, 2, 3].into_iter(), std::slice::from_ref(&saved)).as_deref(),
            Some("t3")
        );
        assert_eq!(
            fold_key(4, 0, [1, 2].into_iter(), std::slice::from_ref(&saved)),
            None
        );
    }
}
