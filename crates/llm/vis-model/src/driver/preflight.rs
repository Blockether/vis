use super::*;

impl ModelDriver {
    pub(super) async fn preflight(
        &self,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        style: ApiStyle,
        model: &Model,
        history: Option<&vis_engine::request_health::EstimateSpan>,
    ) -> Result<Option<ExactInputCount>, Failed> {
        let estimate = vis_engine::request_health::estimate_input_with_history(request, history);
        // This check does not reserve output tokens by default.
        let limit = model.input_budget(0);
        let direct =
            style == ApiStyle::Messages && facts.base_url == "https://api.anthropic.com/v1";
        let count = context::check(
            estimate,
            limit,
            direct.then(|| self.count_tokens(request, facts)),
            async {
                let load = self.0.tokenizer.as_ref()?;
                let tokenizer = load().await?;
                vis_engine::request_health::estimate_input_with_tokenizer(
                    request,
                    tokenizer.as_ref(),
                )
            },
        )
        .await
        .map_err(|overflow| self.context_overflow(request, overflow))?;
        Ok(count.exact.then(|| ExactInputCount {
            model: request.model.clone(),
            tokens: count.tokens,
        }))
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
