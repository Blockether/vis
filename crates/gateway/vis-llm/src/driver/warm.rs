//! Replay the last cache prefix in one independent request.
use super::*;
use crate::{
    cache_warmer::{CacheWarmer, Plan, Savings, WarmCost},
    pricing,
};
use serde::{Deserialize, de::IgnoredAny};
use serde_json::json;
use vis_codec::etag::sha256_hex;
use vis_contract::foreign::{self, filled, maybe, object, rows};

pub(super) struct Binding {
    warmer: CacheWarmer,
    spawn: fn(BoxFuture<'static, ()>),
}

pub(super) struct Source<'a> {
    pub def: &'a Definition,
    pub model: &'a Model,
    pub resolved: &'a Resolved,
    pub request: &'a CanonicalRequest,
    pub turn_id: &'a str,
    pub facts: &'a ProviderFacts,
    pub reply: &'a FinalResponse,
    pub style: ApiStyle,
    pub timeouts: Timeouts,
}

struct Replay {
    route: Route,
    wire: HttpRequest,
    style: ApiStyle,
    scope: String,
    timeouts: Timeouts,
    rates: Pricing,
}

impl ModelDriver {
    /// Keep a refreshable cache alive for this session. The host runs the local timer task.
    pub fn warming(&self, warmer: CacheWarmer, spawn: fn(BoxFuture<'static, ()>)) -> Self {
        let binding = Binding { warmer, spawn };
        Self(self.0.clone(), Some(Arc::new(binding)))
    }

    pub(super) fn warm_generation(&self) -> Option<u64> {
        self.1
            .as_ref()
            .map(|binding| binding.warmer.request_started())
    }

    pub(super) fn plan_warm(&self, generation: Option<u64>, source: Source<'_>) {
        let Some((binding, generation)) = self.1.as_ref().zip(generation) else {
            return;
        };
        let Some((replay, ttl, savings)) = Replay::new(source) else {
            return;
        };
        // The task must not keep the session warmer alive.
        let driver = Self(self.0.clone(), None);
        let replay = Arc::new(replay);
        if let Some(task) = binding.warmer.schedule(
            generation,
            Plan { ttl, savings },
            self.0.clock.clone(),
            self.0.timer.clone(),
            move |at| {
                let (driver, replay) = (driver.clone(), replay.clone());
                Box::pin(async move { driver.replay_warm(&replay, at).await })
            },
        ) {
            (binding.spawn)(task);
        }
    }

    async fn replay_warm(&self, replay: &Replay, started_at: i64) -> Option<WarmCost> {
        let id = &replay.route.provider;
        // A warm replay signs with the primary account; the scope check below drops others.
        let key = &self.health_key(id, None);
        let health = self.health(key);
        let def = self
            .0
            .config
            .lock()
            .providers
            .iter()
            .find(|def| &def.id == id)?
            .clone();
        let trial = match health.lock().claim(key, self.now(), true) {
            Admission::Ready => false,
            Admission::Trial => true,
            _ => return None,
        };
        let _claim = Claim {
            health,
            keys: [key, key],
            trials: [trial, false],
        };
        let resolved = self
            .resolve(id, None, None, replay.timeouts.headers)
            .await
            .ok()?;
        let facts = def.facts(replay.style, &resolved);
        if scope(&facts, &resolved) != replay.scope {
            return None;
        }
        let mut wire = replay.wire.clone();
        wire.headers.extend(signing_headers(&facts));
        let request = CanonicalRequest {
            model: replay.route.model.clone(),
            ..Default::default()
        };
        let reply = self
            .send_wire(
                wire,
                replay.style,
                &request,
                &facts,
                &Slot::silent(),
                replay.timeouts,
            )
            .await
            .ok()?;
        health.lock().accepted(key);
        let usage = reply.usage?;
        Some(WarmCost {
            started_at,
            route: reply.route.unwrap_or_else(|| replay.route.clone()),
            cost: pricing::price(&replay.rates, &usage),
            usage,
        })
    }
}

impl Replay {
    fn new(source: Source<'_>) -> Option<(Self, CacheTtl, Savings)> {
        let Source {
            def,
            model,
            resolved,
            request,
            turn_id,
            facts,
            reply,
            style,
            timeouts,
        } = source;
        if style == ApiStyle::Responses
            || facts.disable_explicit_cache
            || reply.continuation.model_fallback.is_some()
        {
            return None;
        }
        let default_ttl = prompt_cache_ttl(&def.id)?;
        let route = reply
            .route
            .as_ref()
            .filter(|r| r.provider == def.id && r.model == model.name)?;
        let usage = reply.usage.as_ref()?;
        let cached = usage.cache_read.saturating_add(usage.cache_write);
        let rates = model.pricing.as_ref()?;
        let estimate = |ttl| {
            let paid_write = style == ApiStyle::Messages || usage.cache_write != 0;
            Savings::new(rates, usage.input, cached, paid_write.then_some(ttl))
        };
        let short = estimate(CacheTtl::FiveMinutes)?;
        let long = estimate(CacheTtl::OneHour)?;
        // Do not encode the request again unless at least one tier can pay for a warm.
        if !short.worth_warming() && !long.worth_warming() {
            return None;
        }
        let mut wire = match style {
            ApiStyle::Messages => messages::build_request(request, facts),
            ApiStyle::Chat => chat::build_request(request, facts),
            ApiStyle::Gemini => gemini::build_request(request, facts),
            ApiStyle::CloudCode => cloud_code::build_request(
                request,
                facts,
                resolved.cloud_project.as_deref()?,
                turn_id,
            ),
            ApiStyle::Responses => return None,
        };
        let mut body: Value = serde_json::from_slice(&wire.body).ok()?;
        let payload = if style == ApiStyle::CloudCode {
            body.get_mut("request")?
        } else {
            &mut body
        };
        let marks: Marks = foreign::view(&*payload);
        let ttl = marks.ttl().unwrap_or(default_ttl);
        let savings = match ttl {
            CacheTtl::FiveMinutes => short,
            CacheTtl::OneHour => long,
        };
        if !savings.worth_warming() || marks.thinking.has_budget() {
            return None;
        }
        let stream = matches!(style, ApiStyle::Messages | ApiStyle::Chat)
            && vis_llm_providers::codec::requires_stream(facts);
        limit_output(payload, style, facts.completion_token_limit, stream)?;
        if style == ApiStyle::Gemini
            && let Some(base) = wire.url.strip_suffix(":streamGenerateContent?alt=sse")
        {
            wire.url = format!("{base}:generateContent");
        }
        wire.body = serde_json::to_vec(&body).ok()?;
        if !stream {
            wire.headers.remove("accept");
        }
        wire.headers.retain(|name, _| !auth_header(name));
        let scope = scope(&def.facts(style, resolved), resolved);
        Some((
            Self {
                wire,
                route: route.clone(),
                style,
                timeouts,
                rates: rates.clone(),
                scope,
            },
            ttl,
            savings,
        ))
    }
}

fn limit_output(
    body: &mut Value,
    style: ApiStyle,
    completion_limit: bool,
    stream: bool,
) -> Option<()> {
    let fields = body.as_object_mut()?;
    for key in ["thread", "fallbacks"] {
        fields.remove(key);
    }
    if !stream {
        fields.remove("stream");
        fields.remove("stream_options");
    }
    if matches!(style, ApiStyle::Gemini | ApiStyle::CloudCode) {
        let config = fields
            .entry("generationConfig")
            .or_insert_with(|| json!({}));
        config
            .as_object_mut()?
            .insert("maxOutputTokens".into(), json!(1));
    } else {
        let completion_limit = style == ApiStyle::Chat
            && (completion_limit || fields.contains_key("max_completion_tokens"));
        fields.remove("max_tokens");
        fields.remove("max_completion_tokens");
        let key = if completion_limit {
            "max_completion_tokens"
        } else {
            "max_tokens"
        };
        fields.insert(key.into(), json!(1));
    }
    Some(())
}

/// The cache markers and the thinking of a request.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Marks {
    #[serde(deserialize_with = "maybe")]
    cache_control: Option<Marker>,
    #[serde(deserialize_with = "rows")]
    system: Vec<Marked>,
    #[serde(deserialize_with = "rows")]
    tools: Vec<Marked>,
    #[serde(deserialize_with = "rows")]
    messages: Vec<MarkedMessage>,
    #[serde(deserialize_with = "object")]
    thinking: Thinking,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct MarkedMessage {
    #[serde(deserialize_with = "rows")]
    content: Vec<Marked>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Marked {
    #[serde(deserialize_with = "maybe")]
    cache_control: Option<Marker>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Marker {
    #[serde(rename = "type", deserialize_with = "filled")]
    kind: Option<String>,
    #[serde(deserialize_with = "filled")]
    ttl: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Thinking {
    #[serde(rename = "type", deserialize_with = "filled")]
    kind: Option<String>,
    budget_tokens: Option<IgnoredAny>,
}

impl Thinking {
    /// A budget must be less than the output limit, and a warm request has a limit of one token.
    fn has_budget(&self) -> bool {
        self.kind.as_deref() == Some("enabled") && self.budget_tokens.is_some()
    }
}

impl Marks {
    /// The shortest lifetime of the markers, so that no breakpoint expires.
    fn ttl(&self) -> Option<CacheTtl> {
        let messages = self.messages.iter().flat_map(|message| &message.content);
        let blocks = self.system.iter().chain(&self.tools).chain(messages);
        let markers = blocks.filter_map(|block| block.cache_control.as_ref());
        let mut markers = markers
            .chain(&self.cache_control)
            .filter(|marker| marker.kind.as_deref() == Some("ephemeral"))
            .peekable();
        markers.peek()?;
        Some(
            if markers.all(|marker| marker.ttl.as_deref() == Some("1h")) {
                CacheTtl::OneHour
            } else {
                CacheTtl::FiveMinutes
            },
        )
    }
}

/// The auth headers of `facts` with lowercase names, to sign a replayed request.
fn signing_headers(facts: &ProviderFacts) -> impl Iterator<Item = (String, String)> + '_ {
    facts.headers.iter().filter_map(|(name, value)| {
        let name = name.to_ascii_lowercase();
        auth_header(&name).then(|| (name, value.clone()))
    })
}

fn auth_header(name: &str) -> bool {
    matches!(
        name,
        "authorization" | "x-api-key" | "x-goog-api-key" | "proxy-authorization"
    )
}

fn scope(facts: &ProviderFacts, resolved: &Resolved) -> String {
    let headers: Vec<_> = facts
        .headers
        .iter()
        .filter(|(name, _)| resolved.account.is_none() || !auth_header(&name.to_ascii_lowercase()))
        .collect();
    let material = json!([
        facts.base_url,
        facts.anthropic_identity,
        resolved.account,
        resolved.cloud_project,
        resolved.style.map(|s| s as u8),
        headers
    ]);
    sha256_hex(material.to_string().as_bytes())
}

#[cfg(test)]
mod tests;
