use super::*;
use vis_engine::transcript::text_message;
use vis_providers::canonical::Role;

impl ModelDriver {
    pub(super) async fn preflight(
        &self,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        style: ApiStyle,
        model: &Model,
        history: Option<&vis_engine::request_health::EstimateSpan>,
        route: &str,
    ) -> Result<(Option<ExactInputCount>, u64), Failed> {
        let estimate = vis_engine::request_health::estimate_input_with_history(request, history);
        // Codex has no exact input counter. Let the server decide whether the
        // request fits; keep the byte estimate for learning from accepted usage.
        if facts.provider == "openai-codex" && style == ApiStyle::Responses {
            return Ok((None, estimate));
        }
        let tokens = self.0.calibration.table.borrow().tokens(route, estimate);
        // This check does not reserve output tokens by default.
        let limit = model.input_budget(0);
        let direct =
            style == ApiStyle::Messages && facts.base_url == "https://api.anthropic.com/v1";
        let count = context::check(
            tokens,
            limit,
            direct.then(|| self.count_tokens(request, facts)),
        )
        .await
        .map_err(|overflow| self.context_overflow(request, overflow))?;
        let exact = count.exact.then(|| ExactInputCount {
            model: request.model.clone(),
            tokens: count.tokens,
        });
        if let Some(exact) = &exact {
            self.0.learn(route, request, estimate, exact.tokens);
        }
        Ok((exact, estimate))
    }

    /// Count a system prompt with the provider's own counter, as the model sees it.
    /// Only Messages routes have one. Other routes and failures give `None`.
    pub async fn count_system_tokens(
        &self,
        provider: &str,
        model: &str,
        system: &str,
    ) -> Option<u64> {
        let config = self.config();
        let def = config.providers.iter().find(|def| def.id == provider)?;
        let found = self
            .fleet()
            .into_iter()
            .find(|p| p.id == provider)
            .and_then(|p| p.models.into_iter().find(|m| m.name == model))
            .unwrap_or_else(|| self.0.catalog.lookup(def.preset_or_custom(), model));
        (def.style_for(&found) == ApiStyle::Messages).then_some(())?;
        let headers = self.timeouts(def).headers;
        let resolved = self.resolve(provider, None, headers).await.ok()?;
        let request = CanonicalRequest {
            model: model.into(),
            messages: vec![
                text_message(Role::System, system),
                text_message(Role::User, "."),
            ],
            ..CanonicalRequest::default()
        };
        self.count_tokens(&request, &def.facts(ApiStyle::Messages, &resolved))
            .await
    }

    async fn count_tokens(&self, request: &CanonicalRequest, facts: &ProviderFacts) -> Option<u64> {
        let wire = messages::build_count_request(request, facts);
        self.read_before(deadline(self.now(), messages::COUNT_TIMEOUT_MS), async {
            let mut body = Body(self.0.http.send(wire).await.ok()?);
            let status = body.0.status;
            if status != 200 {
                return None;
            }
            let bytes = body.bytes().await.ok()?;
            messages::parse_count_response(status, &bytes)
        })
        .await
        .ok()?
    }

    fn context_overflow(&self, request: &CanonicalRequest, overflow: ContextOverflow) -> Failed {
        let message = format!(
            "Context overflow: {} input tokens exceed the limit of {} for {}. Reduce task content by about {} words or use a model with a larger context.",
            overflow.input.tokens,
            overflow.limit,
            request.model,
            u128::from(overflow.excess()) * 3 / 4,
        );
        let mut failure = self.failed(
            Evidence {
                kind: Some(FailureKind::ContextOverflow),
                message: &message,
                ..Evidence::default()
            },
            "context-overflow",
        );
        failure.overflow = Some(Box::new(overflow));
        failure
    }
}
