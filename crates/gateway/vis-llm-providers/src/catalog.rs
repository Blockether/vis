//! Model discovery and normalized catalog facts. The host owns the live cache.
use crate::{
    codec::ProviderFacts,
    ports::{Header, HttpRequest, Method},
    presets::{ApiStyle, CatalogSource, Preset},
};
use serde::{Deserialize, Deserializer};
use serde_json::{Map, Value};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_contract::{
    foreign::{count, fields, filled, flag, object, read, view, word, words},
    provider::{
        CatalogModel, LimitsReport, Modalities, Pricing, PricingSource, PricingTier,
        RecordingInput, RouterModel, ThinkingDisplayStyle, VerbosityStyle,
    },
};

mod modality;
pub use modality::{Modality, modalities};

pub const LIVE_FRESH_MS: u64 = 60_000;
pub const OPENROUTER_FRESH_MS: u64 = 3_600_000;

const COMPACTION_RESERVE: u64 = 16_384;
/// The window of a model without known limits, as in Pi.
const DEFAULT_WINDOW: u64 = 128_000;

/// Codex chat models, best first. The Codex catalog also lists support and
/// internal traffic; only these three reach the picker and the router.
pub const CODEX_MODELS: &[&str] = &["gpt-6.3-astra", "gpt-6.2-sol", "gpt-6-luna"];

pub fn model_request(
    preset: Preset,
    facts: &ProviderFacts,
    project: Option<&str>,
) -> Option<HttpRequest> {
    if preset.catalog == CatalogSource::CloudCode {
        return Some(crate::codec::cloud_code::fetch_models(facts, project?));
    }
    let base = facts.base_url.trim_end_matches('/');
    let root = base.find("://").map_or(base, |scheme| {
        base.get(scheme + 3..)
            .and_then(|rest| rest.find('/'))
            .and_then(|path| base.get(..scheme + 3 + path))
            .unwrap_or(base)
    });
    let url = match preset.catalog {
        CatalogSource::Codex => format!("{base}/codex/models?client_version=1.0.0"),
        CatalogSource::Copilot => format!("{root}/models"),
        CatalogSource::LmStudio => format!("{root}/api/v0/models"),
        _ => format!("{base}/models"),
    };
    let mut headers = facts.headers.clone();
    if preset.style == ApiStyle::Messages {
        // Anthropic answers 400 without it, and the probe then calls the account degraded.
        if !headers.has(Header::AnthropicVersion) {
            headers.insert(Header::AnthropicVersion, "2023-06-01");
        }
    }
    Some(HttpRequest {
        method: Method::Get,
        url,
        headers,
        body: Vec::new(),
    })
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Model {
    pub name: String,
    pub label: Option<String>,
    pub family: Option<String>,
    pub style: Option<ApiStyle>,
    pub endpoints: Vec<String>,
    pub context: Option<u64>,
    pub input_limit: Option<u64>,
    pub output_limit: Option<u64>,
    pub tool_call: Option<bool>,
    pub parallel_tools: Option<bool>,
    pub reasoning: Option<bool>,
    pub effort_configurable: Option<bool>,
    pub effort_options: Vec<String>,
    pub budget_tokens: bool,
    pub input_modalities: BTreeSet<Modality>,
    pub output_modalities: BTreeSet<Modality>,
    pub vision: Option<bool>,
    pub loaded: Option<bool>,
    pub tokenizer: Option<String>,
    pub pricing: Option<Pricing>,
    pub pricing_source: Option<PricingSource>,
    pub knowledge_cutoff: Option<String>,
    pub release_date: Option<String>,
    pub deprecated: bool,
}

impl Model {
    pub fn from_name(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            ..Self::default()
        }
    }

    /// The output limit of a request with `input` estimated tokens, as in Pi: the maximum of
    /// the model, less only when the window has less room. An unknown maximum gives `None`:
    /// the request then sends no limit. Messages requires one, so it gets a default.
    pub fn output_tokens(&self, style: ApiStyle, input: u64) -> Option<u64> {
        /// Input that the provider counts higher than the estimate still fits.
        const MARGIN: u64 = 4096;
        /// The 15% margin applies only while it leaves this much output.
        const MIN_WITH_RATIO: u64 = 32_768;

        let limit = self.output_limit.or_else(|| {
            (style == ApiStyle::Messages).then_some(crate::codec::messages::DEFAULT_MAX_TOKENS)
        })?;
        let Some(window) = self.context else {
            return Some(limit);
        };
        let free = window.saturating_sub(input);
        let ratio = input.saturating_mul(15).div_ceil(100);
        let mut room = free.saturating_sub(ratio.max(MARGIN));
        if room < MIN_WITH_RATIO {
            room = free.saturating_sub(MARGIN).min(MIN_WITH_RATIO);
        }
        Some(limit.min(room.max(1)))
    }

    /// The part of the window that compaction keeps free for the reply. Pi uses 16 Ki tokens for
    /// every window. A small window keeps a quarter, or compaction would run at every step.
    pub fn compaction_reserve(&self) -> u64 {
        let quarter = self.window() / 4;
        self.output_limit
            .unwrap_or(COMPACTION_RESERVE)
            .min(COMPACTION_RESERVE)
            .min(quarter)
    }

    fn window(&self) -> u64 {
        self.context.or(self.input_limit).unwrap_or(DEFAULT_WINDOW)
    }

    /// Subtract the output reserve from a total window, not an input-only cap.
    pub fn input_budget(&self, reserve: u64) -> u64 {
        match (self.context, self.input_limit) {
            (Some(window), Some(input)) => input.min(window.saturating_sub(reserve)),
            (None, Some(input)) => input,
            (_, None) => self.window().saturating_sub(reserve),
        }
    }

    /// Overlay only known fields. The caller applies explicit config last.
    pub fn overlay(&mut self, live: Self) {
        macro_rules! fields { ($($f:ident),*) => { $(if live.$f.is_some() { self.$f = live.$f; })* }; }
        fields!(
            label,
            family,
            style,
            context,
            input_limit,
            output_limit,
            tool_call,
            parallel_tools,
            reasoning,
            effort_configurable,
            vision,
            loaded,
            tokenizer,
            pricing,
            pricing_source,
            knowledge_cutoff,
            release_date
        );
        if !live.endpoints.is_empty() {
            self.endpoints = live.endpoints;
        }
        self.budget_tokens |= live.budget_tokens;
        if !live.effort_options.is_empty() {
            self.effort_options = live.effort_options;
        }
        if !live.input_modalities.is_empty() {
            self.input_modalities = live.input_modalities;
        }
        if !live.output_modalities.is_empty() {
            self.output_modalities = live.output_modalities;
        }
        self.deprecated |= live.deprecated;
    }

    pub fn chat_capable(&self) -> bool {
        if !self.output_modalities.is_empty() && !self.output_modalities.contains(&Modality::Text) {
            return false;
        }
        let lower = lower(&self.name);
        !lower.split(['-', '_', '.', '/', ':']).any(|token| {
            let token = token.trim_end_matches(|c: char| c.is_ascii_digit());
            matches!(
                token,
                "image"
                    | "video"
                    | "t2v"
                    | "i2v"
                    | "r2v"
                    | "t2i"
                    | "tts"
                    | "asr"
                    | "audio"
                    | "realtime"
                    | "speech"
                    | "transcribe"
                    | "whisper"
                    | "embedding"
                    | "wav2vec"
                    | "canary"
                    | "eleven"
            )
        }) && !lower.contains("dall-e")
            && !lower.contains("stable-diffusion")
    }

    pub fn visible(&self, preset: Preset) -> bool {
        let name = lower(&self.name);
        if !self.chat_capable() {
            return false;
        }
        if matches!(
            preset.catalog,
            CatalogSource::Ollama | CatalogSource::LmStudio
        ) {
            return true;
        }
        if curated(preset) {
            return preset.defaults.contains(&&*name);
        }
        if self.deprecated || name.contains("-preview") || name.contains(":preview") {
            return false;
        }
        if preset.catalog == CatalogSource::Copilot && name == "grok-code-fast-1" {
            return false;
        }
        if let Some(version) = gpt_version(&name) {
            match preset.catalog {
                CatalogSource::Copilot if version < (5, 3) => return false,
                _ => {}
            }
        }
        !(preset.catalog == CatalogSource::Copilot
            && !self.endpoints.is_empty()
            && preset.model_style(&self.name, self.style, &self.endpoints) == ApiStyle::Chat)
    }

    /// Without a `preset`, only what the configuration of the model says.
    pub fn detail(&self, preset: Option<Preset>) -> RouterModel {
        let mut detail = RouterModel {
            name: self.name.clone(),
            recording_inputs: None,
            is_reasoning_effort_configurable: self.effort_configurable.unwrap_or_default(),
            reasoning_effort_options: self.effort_options.clone(),
            verbosity_style: None,
            thinking_display_style: None,
            modalities: self.modalities(),
        };
        let Some(preset) = preset else {
            return detail;
        };
        let style = preset.model_style(&self.name, self.style, &self.endpoints);
        let options = crate::reasoning::options(preset.id, style, self).into_iter();
        detail.reasoning_effort_options = options.map(str::to_owned).collect();
        detail.is_reasoning_effort_configurable =
            crate::reasoning::configurable(preset.id, style, self);
        detail.thinking_display_style = crate::reasoning::adaptive(preset.id, style, self)
            .then_some(ThinkingDisplayStyle::AnthropicDisplay);
        detail.verbosity_style =
            (style == ApiStyle::Responses).then_some(VerbosityStyle::OpenaiText);
        let recordings = [
            (RecordingInput::Audio, Modality::Audio, "audio/wav"),
            (RecordingInput::Video, Modality::Video, "video/mp4"),
        ];
        let recordings = recordings.into_iter().filter(|(_, input, mime)| {
            self.input_modalities.contains(input)
                && crate::codec::accepts_recording(style, preset.id, mime)
        });
        detail.recording_inputs = Some(recordings.map(|(kind, ..)| kind).collect());
        detail
    }

    fn modalities(&self) -> Modalities {
        let words = |set: &BTreeSet<Modality>| set.iter().map(|row| row.word().into()).collect();
        Modalities {
            input: words(&self.inputs()),
            output: words(&self.output_modalities),
        }
    }

    /// The inputs the model reads. A known `vision` settles the image input.
    pub fn inputs(&self) -> BTreeSet<Modality> {
        let mut input = self.input_modalities.clone();
        if self.vision == Some(true) {
            input.insert(Modality::Image);
        }
        if self.vision == Some(false) {
            input.remove(&Modality::Image);
        }
        input
    }

    pub fn wire(
        &self,
        preset: Preset,
        is_available: bool,
        is_default: bool,
        limits: &LimitsReport,
    ) -> CatalogModel {
        let modalities = self.modalities();
        CatalogModel {
            provider: preset.id.into(),
            name: self.name.clone(),
            label: self.label.as_ref().unwrap_or(&self.name).clone(),
            family: self.family.clone().into(),
            pricing: self.pricing.clone(),
            pricing_source: self.pricing_source.into(),
            billing: preset.auth.billing(),
            context: self.context.into(),
            input_limit: self.input_limit.into(),
            output_limit: self.output_limit.into(),
            is_reasoning_supported: self.reasoning.unwrap_or_default(),
            reasoning_options: self.effort_options.clone(),
            is_tools_supported: self.tool_call.unwrap_or_default(),
            is_vision_supported: modalities.input.iter().any(|kind| kind == "image"),
            modalities,
            knowledge_cutoff: self.knowledge_cutoff.clone().into(),
            release_date: self.release_date.clone().into(),
            is_available,
            is_default,
            limits: limits.clone(),
        }
    }
}

/// These subscriptions offer only their curated defaults, even after a live refresh.
/// A route choice asks this of each model, and nearly all names are in lower case.
fn lower(name: &str) -> Cow<'_, str> {
    if name.bytes().any(|byte| byte.is_ascii_uppercase()) {
        name.to_ascii_lowercase().into()
    } else {
        name.into()
    }
}

fn curated(preset: Preset) -> bool {
    preset.catalog == CatalogSource::Codex || preset.id == "anthropic-coding-plan"
}

/// The models a provider row offers. Curated ones follow their preset: newest and strongest first.
pub fn offered_models(preset: Option<Preset>, models: &[Model]) -> Vec<&Model> {
    let mut rows: Vec<_> = models.iter().filter(|m| offered(preset, m)).collect();
    if let Some(preset) = preset.filter(|p| curated(*p)) {
        rows.sort_by_key(|m| {
            preset
                .defaults
                .iter()
                .position(|d| *d == m.name)
                .unwrap_or(usize::MAX)
        });
    }
    rows
}

pub fn offered(preset: Option<Preset>, model: &Model) -> bool {
    match preset {
        Some(preset) if curated(preset) => model.visible(preset),
        _ => model.chat_capable(),
    }
}

fn gpt_version(id: &str) -> Option<(u32, u32)> {
    let mut parts = id.strip_prefix("gpt-")?.split(['-', '.']);
    Some((
        parts.next()?.parse().ok()?,
        parts
            .next()
            .and_then(|s| s.parse().ok())
            .unwrap_or_default(),
    ))
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CatalogError {
    Http(u16),
    InvalidBody,
}

pub(crate) fn cloud_model_enabled(id: &str, disabled: Option<bool>) -> bool {
    !id.trim().is_empty()
        && !id.ends_with("-disabled")
        && !id.starts_with("tab_")
        && disabled != Some(true)
}

/// An object that has the list of models.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Listing {
    data: Value,
    models: Value,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CloudListing {
    #[serde(deserialize_with = "fields")]
    models: Option<Map<String, Value>>,
}

pub fn parse_models(
    source: CatalogSource,
    status: u16,
    body: &str,
) -> Result<Vec<Model>, CatalogError> {
    if !(200..300).contains(&status) {
        return Err(CatalogError::Http(status));
    }
    if source == CatalogSource::CloudCode {
        let listing: CloudListing = read(body).unwrap_or_default();
        let rows = listing.models.ok_or(CatalogError::InvalidBody)?;
        let rows = rows.iter().filter_map(|(id, row)| {
            let live: LiveModel<'_> = view(row);
            let is_enabled = cloud_model_enabled(id, live.disabled);
            is_enabled.then(|| live.model(source, id.clone(), view(row)))
        });
        return Ok(rows.collect());
    }
    let listing: Listing = read(body).unwrap_or_default();
    let rows = match (listing.data, listing.models) {
        (Value::Array(rows), _) | (_, Value::Array(rows)) => rows,
        // The answer is the list.
        _ => serde_json::from_str(body).map_err(|_| CatalogError::InvalidBody)?,
    };
    Ok(rows
        .iter()
        .filter_map(|row| {
            let live: LiveModel<'_> = view(row);
            let id = live.id(source).or_else(|| nonblank(row.as_str()?))?;
            Some(live.model(source, id, view(row)))
        })
        .collect())
}

fn nonblank(text: &str) -> Option<String> {
    (!text.trim().is_empty()).then(|| text.to_owned())
}

/// The texts of a list that are more than spaces.
fn names<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<String>, D::Error> {
    let mut names = words(from)?;
    names.retain(|name| !name.trim().is_empty());
    Ok(names)
}

/// A count that is more than zero.
fn positive<'de, D: Deserializer<'de>>(from: D) -> Result<Option<u64>, D::Error> {
    Ok(count(from)?.filter(|n| *n > 0))
}

/// One model of a live catalog. Each provider fills other keys.
#[derive(Default, Deserialize)]
#[serde(default)]
struct LiveModel<'a> {
    #[serde(deserialize_with = "filled")]
    id: Option<String>,
    #[serde(deserialize_with = "filled")]
    slug: Option<String>,
    #[serde(deserialize_with = "filled")]
    key: Option<String>,
    #[serde(deserialize_with = "filled")]
    display_name: Option<String>,
    #[serde(rename = "displayName", deserialize_with = "filled")]
    camel_display_name: Option<String>,
    #[serde(deserialize_with = "filled")]
    name: Option<String>,
    #[serde(deserialize_with = "object")]
    model_info: Facts,
    #[serde(deserialize_with = "object")]
    capabilities: Capabilities,
    #[serde(deserialize_with = "names")]
    supported_endpoints: Vec<String>,
    #[serde(deserialize_with = "names")]
    supported_parameters: Vec<String>,
    #[serde(deserialize_with = "modalities")]
    input_modalities: BTreeSet<Modality>,
    #[serde(deserialize_with = "object")]
    architecture: Architecture,
    #[serde(deserialize_with = "object")]
    top_provider: TopProvider,
    #[serde(deserialize_with = "object")]
    pricing: TokenPrices,
    #[serde(deserialize_with = "positive")]
    loaded_context_length: Option<u64>,
    #[serde(deserialize_with = "positive")]
    max_context_length: Option<u64>,
    #[serde(borrow, deserialize_with = "word")]
    state: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "flag")]
    disabled: Option<bool>,
    #[serde(rename = "maxTokens", deserialize_with = "positive")]
    max_tokens: Option<u64>,
    #[serde(rename = "maxOutputTokens", deserialize_with = "positive")]
    max_output_tokens: Option<u64>,
    #[serde(rename = "supportsImages", deserialize_with = "flag")]
    supports_images: Option<bool>,
    #[serde(rename = "supportsThinking", deserialize_with = "flag")]
    supports_thinking: Option<bool>,
}

/// The facts of a model, in its row or in the `model_info` of the row.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Facts {
    #[serde(deserialize_with = "positive")]
    context_window: Option<u64>,
    #[serde(deserialize_with = "positive")]
    context_length: Option<u64>,
    #[serde(deserialize_with = "positive")]
    max_input_tokens: Option<u64>,
    #[serde(rename = "inputTokenLimit", deserialize_with = "positive")]
    input_token_limit: Option<u64>,
    #[serde(deserialize_with = "positive")]
    max_output_tokens: Option<u64>,
    #[serde(rename = "outputTokenLimit", deserialize_with = "positive")]
    output_token_limit: Option<u64>,
    #[serde(deserialize_with = "positive")]
    max_tokens: Option<u64>,
    #[serde(deserialize_with = "flag")]
    supports_function_calling: Option<bool>,
    #[serde(deserialize_with = "flag")]
    supports_parallel_function_calling: Option<bool>,
    #[serde(deserialize_with = "flag")]
    supports_vision: Option<bool>,
    #[serde(deserialize_with = "flag")]
    supports_reasoning: Option<bool>,
    #[serde(deserialize_with = "filled")]
    tokenizer: Option<String>,
    /// The words of LM Studio.
    #[serde(rename = "capabilities", deserialize_with = "names")]
    abilities: Vec<String>,
}

/// The `capabilities` of Copilot. LM Studio writes a list of words there: `Facts::abilities`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Capabilities {
    #[serde(deserialize_with = "object")]
    limits: CapabilityLimits,
    #[serde(deserialize_with = "object")]
    supports: Supports,
    #[serde(deserialize_with = "filled")]
    tokenizer: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CapabilityLimits {
    #[serde(deserialize_with = "positive")]
    max_context_window_tokens: Option<u64>,
    #[serde(deserialize_with = "positive")]
    max_prompt_tokens: Option<u64>,
    #[serde(deserialize_with = "positive")]
    max_output_tokens: Option<u64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Supports {
    #[serde(deserialize_with = "flag")]
    tool_calls: Option<bool>,
    #[serde(deserialize_with = "flag")]
    parallel_tool_calls: Option<bool>,
    #[serde(deserialize_with = "flag")]
    vision: Option<bool>,
    #[serde(deserialize_with = "flag")]
    reasoning: Option<bool>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Architecture {
    #[serde(deserialize_with = "modalities")]
    input_modalities: BTreeSet<Modality>,
    #[serde(deserialize_with = "modalities")]
    output_modalities: BTreeSet<Modality>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct TopProvider {
    #[serde(deserialize_with = "positive")]
    max_completion_tokens: Option<u64>,
    #[serde(deserialize_with = "positive")]
    context_length: Option<u64>,
}

/// USD for one token. OpenRouter writes each price as a text.
#[derive(Default, Deserialize)]
#[serde(default)]
struct TokenPrices {
    #[serde(deserialize_with = "price")]
    prompt: Option<f64>,
    #[serde(deserialize_with = "price")]
    completion: Option<f64>,
    #[serde(deserialize_with = "price")]
    input_cache_read: Option<f64>,
    #[serde(deserialize_with = "price")]
    input_cache_write: Option<f64>,
}

fn price<'de, D: Deserializer<'de>>(from: D) -> Result<Option<f64>, D::Error> {
    let value = Value::deserialize(from)?;
    let price = value.as_f64().or_else(|| value.as_str()?.parse().ok());
    Ok(price.filter(|n| *n >= 0.0))
}

impl TokenPrices {
    fn per_million(&self) -> Option<Pricing> {
        let rate = |price: Option<f64>| price.map(|n| n * 1_000_000.0).filter(|n| n.is_finite());
        Some(Pricing {
            cache_read: rate(self.input_cache_read),
            cache_write: rate(self.input_cache_write),
            tiers: Some(Vec::new()),
            ..Pricing::new(rate(self.prompt)?, rate(self.completion)?)
        })
    }
}

impl LiveModel<'_> {
    fn id(&self, source: CatalogSource) -> Option<String> {
        let key = self.key.as_ref();
        let key = key.filter(|_| source == CatalogSource::LmStudio);
        self.id.as_ref().or(self.slug.as_ref()).or(key).cloned()
    }

    /// `row` has the facts that the row itself gives. A fact in `model_info` comes first.
    fn model(self, source: CatalogSource, name: String, row: Facts) -> Model {
        let abilities = row.abilities;
        let info = self.model_info;
        let Capabilities {
            limits,
            supports,
            tokenizer,
        } = self.capabilities;
        let mut model = Model {
            name,
            label: self.display_name.or(self.camel_display_name).or(self.name),
            context: (info.context_window.or(row.context_window))
                .or(info.context_length.or(row.context_length))
                .or(limits.max_context_window_tokens),
            input_limit: (info.max_input_tokens.or(row.max_input_tokens))
                .or(info.input_token_limit.or(row.input_token_limit))
                .or(limits.max_prompt_tokens),
            output_limit: (info.max_output_tokens.or(row.max_output_tokens))
                .or(info.output_token_limit.or(row.output_token_limit))
                .or(limits.max_output_tokens)
                .or(self.top_provider.max_completion_tokens)
                .or(info.max_tokens.or(row.max_tokens)),
            tool_call: (supports.tool_calls)
                .or(info.supports_function_calling)
                .or(row.supports_function_calling),
            parallel_tools: (supports.parallel_tool_calls)
                .or(info.supports_parallel_function_calling)
                .or(row.supports_parallel_function_calling),
            vision: (supports.vision)
                .or(info.supports_vision)
                .or(row.supports_vision),
            reasoning: (supports.reasoning)
                .or(info.supports_reasoning)
                .or(row.supports_reasoning),
            endpoints: self.supported_endpoints,
            tokenizer: tokenizer.or(info.tokenizer).or(row.tokenizer),
            ..Model::default()
        };
        match source {
            CatalogSource::Codex => {
                model.input_modalities = self.input_modalities;
            }
            CatalogSource::LmStudio => {
                let has = |word: &str| {
                    let is_there = abilities.iter().any(|ability| ability == word);
                    is_there.then_some(true)
                };
                model.context = self
                    .loaded_context_length
                    .or(self.max_context_length)
                    .or(model.context);
                model.tool_call = has("tool_use").or(model.tool_call);
                model.vision = has("vision").or(model.vision);
                model.loaded = self.state.map(|state| state == "loaded");
            }
            CatalogSource::CloudCode => {
                model.context = self.max_tokens.or(model.context);
                model.output_limit = self.max_output_tokens.or(model.output_limit);
                model.vision = self.supports_images.or(model.vision);
                model.reasoning = self.supports_thinking.or(model.reasoning);
            }
            CatalogSource::OpenRouter => {
                model.input_modalities = self.architecture.input_modalities;
                model.output_modalities = self.architecture.output_modalities;
                let has = |word: &str| self.supported_parameters.iter().any(|w| w == word);
                if !self.supported_parameters.is_empty() {
                    model.tool_call = Some(has("tools"));
                    model.reasoning = Some(has("reasoning"));
                }
                model.context = self.top_provider.context_length.or(model.context);
                if has("reasoning") || has("reasoning_effort") {
                    model.effort_configurable = Some(true);
                }
                model.pricing = self.pricing.per_million();
                model.pricing_source = model.pricing.as_ref().map(|_| PricingSource::Provider);
            }
            CatalogSource::ModelsDev(_) | CatalogSource::Copilot | CatalogSource::Ollama => {}
        }
        model
    }
}

/// The models of the models.dev subset, by provider and by id.
type KnownModels = BTreeMap<String, BTreeMap<String, KnownModel>>;

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
struct KnownModel {
    name: Option<String>,
    family: Option<String>,
    limit: KnownLimit,
    tool_call: Option<bool>,
    reasoning: Option<bool>,
    reasoning_options: Vec<ReasoningOption>,
    modalities: KnownModalities,
    knowledge: Option<String>,
    release_date: Option<String>,
    status: Option<Status>,
    cost: Option<Cost>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
struct KnownLimit {
    context: u64,
    input: u64,
    output: u64,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
struct KnownModalities {
    input: BTreeSet<Modality>,
    output: BTreeSet<Modality>,
}

#[derive(Debug, Deserialize, PartialEq)]
#[serde(rename_all = "snake_case")]
enum Status {
    Deprecated,
    #[serde(other)]
    Other,
}

/// How a model lets the caller set its reasoning.
#[derive(Clone, Copy, Debug, Deserialize, PartialEq)]
#[serde(rename_all = "snake_case")]
enum ReasoningControl {
    Effort,
    BudgetTokens,
    #[serde(other)]
    Other,
}

#[derive(Debug, Deserialize)]
struct ReasoningOption {
    r#type: ReasoningControl,
    #[serde(default)]
    values: Vec<String>,
}

/// USD for a million tokens.
#[derive(Debug, Deserialize)]
struct Cost {
    input: f64,
    output: f64,
    cache_read: Option<f64>,
    cache_write: Option<f64>,
    #[serde(default)]
    tiers: Vec<CostTier>,
}

#[derive(Debug, Deserialize)]
struct CostTier {
    input: f64,
    output: f64,
    cache_read: Option<f64>,
    cache_write: Option<f64>,
    tier: TierStart,
}

#[derive(Debug, Deserialize)]
struct TierStart {
    r#type: TierKind,
    size: u64,
}

#[derive(Debug, Deserialize, PartialEq)]
#[serde(rename_all = "snake_case")]
enum TierKind {
    Context,
    #[serde(other)]
    Other,
}

impl KnownModel {
    fn model(&self, id: &str) -> Model {
        let options = |kind| {
            let options = self.reasoning_options.iter();
            options.filter(move |option| option.r#type == kind)
        };
        let known = |count: u64| (count > 0).then_some(count);
        Model {
            name: id.into(),
            label: self.name.clone(),
            family: self.family.clone(),
            context: known(self.limit.context),
            input_limit: known(self.limit.input),
            output_limit: known(self.limit.output),
            tool_call: self.tool_call,
            reasoning: self.reasoning,
            effort_options: options(ReasoningControl::Effort)
                .flat_map(|o| o.values.clone())
                .collect(),
            budget_tokens: options(ReasoningControl::BudgetTokens).next().is_some(),
            input_modalities: self.modalities.input.clone(),
            output_modalities: self.modalities.output.clone(),
            pricing: self.cost.as_ref().map(|cost| cost.pricing(id)),
            knowledge_cutoff: self.knowledge.clone(),
            release_date: self.release_date.clone(),
            deprecated: self.status == Some(Status::Deprecated),
            ..Model::default()
        }
    }
}

impl Cost {
    /// Only a Claude model gets the tiers.
    fn pricing(&self, id: &str) -> Pricing {
        let tiers = self.tiers.iter().filter(|cost| {
            id.starts_with("claude-") && cost.tier.r#type == TierKind::Context && cost.tier.size > 0
        });
        let tiers = tiers.map(|cost| PricingTier {
            input: Some(cost.input),
            output: Some(cost.output),
            cache_read: cost.cache_read,
            cache_write: cost.cache_write,
            ..PricingTier::new(cost.tier.size)
        });
        Pricing {
            cache_read: self.cache_read,
            cache_write: self.cache_write,
            tiers: Some(tiers.collect()),
            ..Pricing::new(self.input, self.output)
        }
    }
}

const MODEL_FRAME: &[u8] = include_bytes!("models.dev.gen.json.zst");
const MODEL_BYTES: usize = include_bytes!("models.dev.json").len();
#[expect(
    clippy::expect_used,
    reason = "the models.dev subset is embedded at compile time and a test reads it"
)]
static MODELS: LazyLock<KnownModels> = LazyLock::new(|| {
    let decoded = vis_codec::compression::decompress(MODEL_FRAME, MODEL_BYTES)
        .expect("compressed models.dev subset");
    serde_json::from_slice(&decoded).expect("pinned models.dev subset")
});

#[derive(Clone, Debug)]
pub struct Catalog(&'static LazyLock<KnownModels>);
impl Default for Catalog {
    fn default() -> Self {
        Self(&MODELS)
    }
}

impl Catalog {
    pub fn lookup(&self, preset: Preset, id: &str) -> Model {
        let source = match preset.catalog {
            CatalogSource::ModelsDev(source) => source,
            CatalogSource::Codex => "openai",
            CatalogSource::Copilot => "github-copilot",
            CatalogSource::CloudCode => "google",
            _ => "",
        };
        let known = self.0.get(source);
        let known = known.and_then(|rows| rows.get(id).or_else(|| rows.get(&id.replace('.', "-"))));
        let mut model = known.map_or_else(|| Model::from_name(id), |known| known.model(id));
        seed(preset, &mut model);
        model.pricing_source = model.pricing.as_ref().map(|_| PricingSource::Catalog);
        model
    }

    pub fn hydrate(&self, preset: Preset, configured: &[Model], live: &[Model]) -> Vec<Model> {
        let live_by_name: BTreeMap<_, _> = live.iter().map(|m| (m.name.as_str(), m)).collect();
        let mut seen = BTreeSet::new();
        let mut result = Vec::new();
        for config in configured {
            if !seen.insert(config.name.clone()) {
                continue;
            }
            let mut model = self.lookup(preset, &config.name);
            if let Some(found) = live_by_name.get(config.name.as_str()) {
                model.overlay((*found).clone());
            }
            model.overlay(config.clone());
            result.push(model);
        }
        for wire in live {
            if seen.insert(wire.name.clone()) {
                let mut model = self.lookup(preset, &wire.name);
                model.overlay(wire.clone());
                result.push(model);
            }
        }
        result
    }
}

fn seed(p: Preset, m: &mut Model) {
    if p.id == "alibaba-token-plan" && m.name == "qwen3.8-max" {
        m.context = Some(1_000_000);
        m.output_limit = Some(131_072);
        m.tool_call = Some(true);
    }
    if matches!(p.id, "openai" | "openai-codex" | "github-copilot") {
        let (label, rates, wide) = match m.name.as_str() {
            "gpt-6.2-sol" => (
                "GPT-6.2 Sol",
                [2.0, 10.0, 0.10, 2.50],
                [4.0, 15.0, 0.20, 5.0],
            ),
            "gpt-6.3-astra" => (
                "GPT-6.3 Astra",
                [8.0, 40.0, 0.40, 10.0],
                [16.0, 60.0, 0.80, 20.0],
            ),
            "gpt-6.2-astra" => (
                "GPT-6.2 Astra",
                [8.0, 40.0, 0.40, 10.0],
                [16.0, 60.0, 0.80, 20.0],
            ),
            "gpt-6-luna" => (
                "GPT-6 Luna",
                [0.10, 0.50, 0.01, 0.125],
                [0.20, 0.75, 0.02, 0.25],
            ),
            _ => return,
        };
        m.label = Some(label.into());
        m.context = Some(922_000);
        m.input_limit = Some(922_000);
        m.output_limit = Some(128_000);
        m.tool_call = Some(true);
        m.reasoning = Some(true);
        m.style = Some(ApiStyle::Responses);
        m.input_modalities = [Modality::Text, Modality::Image].into();
        if p.id == "openai-codex" && m.name == "gpt-6.3-astra" {
            m.input_modalities.insert(Modality::Audio);
        }
        m.output_modalities = [Modality::Text].into();
        m.effort_options = ["low", "medium", "high", "xhigh", "max"]
            .into_iter()
            .map(str::to_owned)
            .collect();
        if m.name == "gpt-6-luna" {
            m.effort_options.insert(0, "none".into());
        }
        let [input, output, cache_read, cache_write] = rates;
        let [wide_input, wide_output, wide_read, wide_write] = wide;
        m.pricing = Some(Pricing {
            cache_read: Some(cache_read),
            cache_write: Some(cache_write),
            tiers: Some(vec![PricingTier {
                input: Some(wide_input),
                output: Some(wide_output),
                cache_read: Some(wide_read),
                cache_write: Some(wide_write),
                ..PricingTier::new(272_000)
            }]),
            ..Pricing::new(input, output)
        });
    }
}
