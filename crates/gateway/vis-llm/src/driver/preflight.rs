use super::*;
use vis_engine::cache::{Fingerprint, fingerprints};
use vis_engine::transcript::text_message;
use vis_llm_providers::canonical::Role;

/// The gateway appends replayed images after the growing conversation.
/// Match that suffix separately so its measured charge is carried only once.
struct Sample {
    run: Run,
    iteration: u64,
    route: String,
    tools: [u8; 32],
    messages: Vec<Fingerprint>,
    images: Option<Fingerprint>,
    units: u64,
    input: u64,
}

#[derive(Default)]
pub(super) struct Prediction {
    pub(super) units: u64,
    pub(super) tokens: u64,
    sample: Option<Sample>,
}

#[derive(Default)]
pub(super) struct Measurements(std::collections::VecDeque<Sample>);

fn has_image(message: &vis_llm_providers::canonical::Message) -> bool {
    message
        .parts
        .iter()
        .any(|part| matches!(part.content, Content::Image { .. }))
}

impl Learned {
    /// Hashes the request before it takes the lock of the samples.
    pub(super) fn predict(
        &self,
        call: &CallRequest,
        route: &str,
        request: &CanonicalRequest,
        history: Option<&vis_engine::driver::SettledHistory>,
    ) -> Prediction {
        let tokens = |units| self.table.lock().tokens(route, units);
        let units = vis_engine::request_health::estimate_input_with_history(
            request,
            history.map(|h| &h.estimate),
        );
        // The text calibration learns bytes per token, not pixels per token.
        let pixels: u64 = request
            .messages
            .iter()
            .map(vis_engine::image_tokens::message)
            .sum();
        let mut prediction = Prediction {
            units,
            tokens: tokens(units.saturating_sub(pixels)).saturating_add(pixels),
            sample: None,
        };
        let run = &call.run;
        if run.run_id.is_empty() || run.session_id.is_empty() {
            return prediction;
        }
        let mut messages = fingerprints(
            &request.messages,
            history.and_then(|h| h.fingerprints.as_ref()),
        );
        if messages.is_empty() {
            return prediction;
        }
        let images = if request.messages.last().is_some_and(has_image) {
            messages.pop()
        } else {
            None
        };
        let tools =
            vis_codec::etag::sha256(&serde_json::to_vec(&request.tools).unwrap_or_default());
        if let Some(old) = self
            .measurements
            .lock()
            .0
            .iter()
            .find(|old| &old.run == run && old.route == route)
            && old.iteration.checked_add(1) == Some(call.iteration)
            && old.tools == tools
            && old.images == images
            && messages.starts_with(&old.messages)
            && let Some(delta) = units.checked_sub(old.units)
            && let Some(suffix) = request.messages.get(old.messages.len()..messages.len())
            && !suffix.iter().any(has_image)
        {
            prediction.tokens = old.input.saturating_add(tokens(delta));
        }
        prediction.sample = Some(Sample {
            run: run.clone(),
            iteration: call.iteration,
            route: route.into(),
            messages,
            images,
            tools,
            units,
            input: 0,
        });
        prediction
    }
}

impl Measurements {
    pub(super) fn record(&mut self, prediction: Prediction, input: u64) {
        if let Some(mut sample) = prediction.sample
            && input > 0
        {
            sample.input = input;
            self.0.retain(|old| old.run != sample.run);
            self.0.push_front(sample);
            self.0.truncate(64);
        }
    }
}

impl ModelDriver {
    pub(super) async fn preflight(
        &self,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        style: ApiStyle,
        model: &Model,
        tokens: u64,
    ) -> Result<Option<ExactInputCount>, Failed> {
        // Codex has no exact input counter. Let the server decide whether the
        // request fits; keep the byte estimate for learning from accepted usage.
        if facts.provider == "openai-codex" && style == ApiStyle::Responses {
            return Ok(None);
        }
        // This check does not reserve output tokens. A default window is only a guess, so it
        // never refuses a request: the provider decides.
        let is_known = model.context.or(model.input_limit).is_some();
        let limit = if is_known {
            model.input_budget(0)
        } else {
            u64::MAX
        };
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
        Ok(exact)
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
        let resolved = self.resolve(provider, None, None, headers).await.ok()?;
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
