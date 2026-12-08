//! Model-facing pressure uses the newest provider measurement for this session.
use super::*;
use vis_engine::context::{self, Budget, Limits, Utilization};

impl TurnPolicy {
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

    fn pressure(&self, budget: Budget, measured: u64) -> Utilization {
        let folded = self.folds.as_ref().map_or(0, |folds| {
            let folds = folds.borrow();
            (1..self.turn_position)
                .take_while(|turn| folds.iter().any(|intent| intent.turns.contains(turn)))
                .last()
                .unwrap_or(0)
        });
        context::utilization(
            budget,
            Some(measured),
            self.runtime.is_some(),
            self.turn_position,
            folded,
            |scope| {
                self.runtime
                    .as_ref()
                    .map(|runtime| runtime.fold_call(scope))
                    .unwrap_or_default()
            },
        )
    }

    pub(super) async fn record_pressure(&self, run: &Run, budget: Budget, measured: u64) {
        if measured == 0 {
            return;
        }
        self.measured.set(Some(measured));
        let snapshot = self.pressure(budget, measured);
        let fields = [("session_utilization".into(), json!(snapshot))]
            .into_iter()
            .collect();
        if let Err(error) = self
            .host
            .0
            .store
            .merge_turn_context(run.clone(), fields)
            .await
        {
            store_warning("save session utilization", error);
        }
    }

    pub(super) fn project_pressure(&self, request: &mut driver::CallRequest) {
        let Some(measured) = self.measured.get() else {
            return;
        };
        let budget = self.context_budget(request, request.route.as_ref());
        if let Some(hint) = self.pressure(budget, measured).hint {
            request
                .request_mut()
                .messages
                .push(text_message(Role::User, hint));
        }
    }
}
