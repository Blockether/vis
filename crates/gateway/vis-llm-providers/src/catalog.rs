//! Model discovery and normalized catalog facts. The host owns the live cache.
use crate::{
    codec::ProviderFacts,
    ports::{HttpRequest, Method},
    presets::{ApiStyle, CatalogSource, Preset},
};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};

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
        headers
            .entry("anthropic-version".into())
            .or_insert_with(|| "2023-06-01".into());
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
    pub input_modalities: BTreeSet<String>,
    pub output_modalities: BTreeSet<String>,
    pub vision: Option<bool>,
    pub loaded: Option<bool>,
    pub tokenizer: Option<String>,
    pub pricing: Option<Value>,
    pub pricing_source: Option<&'static str>,
    pub knowledge_cutoff: Option<String>,
    pub release_date: Option<String>,
    pub deprecated: bool,
}

fn text(v: &Value) -> Option<String> {
    v.as_str()
        .filter(|s| !s.trim().is_empty())
        .map(str::to_owned)
}
fn positive(v: &Value) -> Option<u64> {
    v.as_u64().filter(|n| *n > 0)
}
fn numbers<'a>(vs: impl IntoIterator<Item = &'a Value>) -> Option<u64> {
    vs.into_iter().find_map(positive)
}
fn strings(v: &Value) -> impl Iterator<Item = String> + '_ {
    v.as_array().into_iter().flatten().filter_map(text)
}
fn flag(value: &Value, key: &str, fallback: &Value) -> Option<bool> {
    value[key].as_bool().or_else(|| fallback.as_bool())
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
        if !self.output_modalities.is_empty() && !self.output_modalities.contains("text") {
            return false;
        }
        let lower = self.name.to_ascii_lowercase();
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
        let name = self.name.to_ascii_lowercase();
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
            return preset.defaults.contains(&name.as_str());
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

    pub fn detail(&self, preset: Preset) -> Value {
        let style = preset.model_style(&self.name, self.style, &self.endpoints);
        let options = crate::reasoning::options(preset.id, style, self);
        let configurable = crate::reasoning::configurable(preset.id, style, self);
        let display =
            crate::reasoning::adaptive(preset.id, style, self).then_some("anthropic-display");
        let recording_inputs: Vec<_> = [("audio", "audio/wav"), ("video", "video/mp4")]
            .into_iter()
            .filter_map(|(kind, mime)| {
                (self.input_modalities.contains(kind)
                    && crate::codec::accepts_recording(style, preset.id, mime))
                .then_some(kind)
            })
            .collect();
        json!({"name":self.name,"recording_inputs":recording_inputs,"is_reasoning_effort_configurable":configurable,"reasoning_effort_options":options,"verbosity_style":(style==ApiStyle::Responses).then_some("openai-text"),"thinking_display_style":display,"modalities":{"input":self.inputs(),"output":self.output_modalities}})
    }

    /// The inputs the model reads. A known `vision` settles the image input.
    pub fn inputs(&self) -> BTreeSet<String> {
        let mut input = self.input_modalities.clone();
        if self.vision == Some(true) {
            input.insert("image".into());
        }
        if self.vision == Some(false) {
            input.remove("image");
        }
        input
    }

    pub fn wire(&self, preset: Preset, available: bool, is_default: bool, limits: &Value) -> Value {
        let input = self.inputs();
        json!({"provider":preset.id,"name":self.name,"label":self.label.as_deref().unwrap_or(&self.name),"family":self.family,
            "pricing":self.pricing,"pricing_source":self.pricing_source,"billing":preset.auth.billing(),"context":self.context,"input_limit":self.input_limit,"output_limit":self.output_limit,
            "is_reasoning_supported":self.reasoning.unwrap_or_default(),"reasoning_options":self.effort_options,"is_tools_supported":self.tool_call.unwrap_or_default(),"is_vision_supported":input.contains("image"),
            "modalities":{"input":input,"output":self.output_modalities},"knowledge_cutoff":self.knowledge_cutoff,"release_date":self.release_date,"is_available":available,"is_default":is_default,"limits":limits})
    }
}

/// These subscriptions offer only their curated defaults, even after a live refresh.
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

/// Return the visible model names and the count excluded from the picker.
pub fn model_names(preset: Preset, models: &[Model], show_all: bool) -> Value {
    let mut shown: Vec<_> = models
        .iter()
        .filter(|model| show_all || model.visible(preset))
        .collect();
    if curated(preset) {
        shown.sort_by_key(|m| {
            preset
                .defaults
                .iter()
                .position(|d| *d == m.name)
                .unwrap_or(usize::MAX)
        });
    }
    let names = shown.iter().map(|model| &model.name).collect::<Vec<_>>();
    json!({"hidden_count":models.len()-names.len(),"models":names})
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

pub fn cloud_model_enabled(id: &str, v: &Value) -> bool {
    !id.trim().is_empty()
        && !id.ends_with("-disabled")
        && !id.starts_with("tab_")
        && v["disabled"] != true
}

pub fn parse_models(
    source: CatalogSource,
    status: u16,
    v: &Value,
) -> Result<Vec<Model>, CatalogError> {
    if !(200..300).contains(&status) {
        return Err(CatalogError::Http(status));
    }
    if source == CatalogSource::CloudCode {
        return Ok(v["models"]
            .as_object()
            .ok_or(CatalogError::InvalidBody)?
            .iter()
            .filter(|(id, v)| cloud_model_enabled(id, v))
            .map(|(id, v)| live_model(source, id, v))
            .collect());
    }
    let rows = v
        .as_array()
        .or_else(|| v["data"].as_array())
        .or_else(|| v["models"].as_array())
        .ok_or(CatalogError::InvalidBody)?;
    Ok(rows
        .iter()
        .filter_map(|row| {
            let id = text(&row["id"])
                .or_else(|| text(&row["slug"]))
                .or_else(|| {
                    (source == CatalogSource::LmStudio)
                        .then(|| text(&row["key"]))
                        .flatten()
                })
                .or_else(|| text(row))?;
            Some(live_model(source, &id, row))
        })
        .collect())
}

fn live_model(source: CatalogSource, id: &str, v: &Value) -> Model {
    let info = |field: &str| v["model_info"].get(field).unwrap_or(&v[field]);
    let limits = &v["capabilities"]["limits"];
    let supports = &v["capabilities"]["supports"];
    let mut model = Model {
        name: id.into(),
        label: text(&v["display_name"])
            .or_else(|| text(&v["displayName"]))
            .or_else(|| text(&v["name"])),
        context: numbers([
            info("context_window"),
            info("context_length"),
            &limits["max_context_window_tokens"],
        ]),
        input_limit: numbers([
            info("max_input_tokens"),
            info("inputTokenLimit"),
            &limits["max_prompt_tokens"],
        ]),
        output_limit: numbers([
            info("max_output_tokens"),
            info("outputTokenLimit"),
            &limits["max_output_tokens"],
            &v["top_provider"]["max_completion_tokens"],
            info("max_tokens"),
        ]),
        tool_call: flag(supports, "tool_calls", info("supports_function_calling")),
        parallel_tools: flag(
            supports,
            "parallel_tool_calls",
            info("supports_parallel_function_calling"),
        ),
        vision: flag(supports, "vision", info("supports_vision")),
        reasoning: flag(supports, "reasoning", info("supports_reasoning")),
        endpoints: strings(&v["supported_endpoints"]).collect(),
        tokenizer: text(&v["capabilities"]["tokenizer"]).or_else(|| text(info("tokenizer"))),
        ..Model::default()
    };
    match source {
        CatalogSource::Codex => {
            model.input_modalities = strings(&v["input_modalities"]).collect();
        }
        CatalogSource::LmStudio => {
            let caps: BTreeSet<_> = strings(&v["capabilities"]).collect();
            model.context =
                numbers([&v["loaded_context_length"], &v["max_context_length"]]).or(model.context);
            model.tool_call = caps
                .contains("tool_use")
                .then_some(true)
                .or(model.tool_call);
            model.vision = caps.contains("vision").then_some(true).or(model.vision);
            model.loaded = v["state"].as_str().map(|s| s == "loaded");
        }
        CatalogSource::CloudCode => {
            model.context = positive(&v["maxTokens"]).or(model.context);
            model.output_limit = positive(&v["maxOutputTokens"]).or(model.output_limit);
            model.vision = v["supportsImages"].as_bool().or(model.vision);
            model.reasoning = v["supportsThinking"].as_bool().or(model.reasoning);
        }
        CatalogSource::OpenRouter => {
            model.input_modalities = strings(&v["architecture"]["input_modalities"]).collect();
            model.output_modalities = strings(&v["architecture"]["output_modalities"]).collect();
            let parameters: BTreeSet<_> = strings(&v["supported_parameters"]).collect();
            if !parameters.is_empty() {
                model.tool_call = Some(parameters.contains("tools"));
                model.reasoning = Some(parameters.contains("reasoning"));
            }
            model.context = positive(&v["top_provider"]["context_length"]).or(model.context);
            if parameters.contains("reasoning") || parameters.contains("reasoning_effort") {
                model.effort_configurable = Some(true);
            }
            model.pricing = price(
                &v["pricing"],
                [
                    "prompt",
                    "completion",
                    "input_cache_read",
                    "input_cache_write",
                ],
                1_000_000.0,
            );
            model.pricing_source = model.pricing.as_ref().map(|_| "provider");
        }
        _ => {}
    }
    model
}

fn price(v: &Value, fields: [&str; 4], scale: f64) -> Option<Value> {
    let mut out = rates(v, fields, scale)?;
    out["tiers"] = json!([]);
    Some(out)
}

fn rates(v: &Value, fields: [&str; 4], scale: f64) -> Option<Value> {
    let read = |key| {
        v[key]
            .as_f64()
            .or_else(|| v[key].as_str().and_then(|s| s.parse().ok()))
            .filter(|n| n.is_finite() && *n >= 0.0)
            .map(|n| n * scale)
            .filter(|n| n.is_finite())
    };
    let mut out = json!({"input":read(fields[0])?,"output":read(fields[1])?});
    for (wire, key) in fields[2..].iter().zip(["cache_read", "cache_write"]) {
        if let Some(rate) = read(*wire)
            && let Some(out) = out.as_object_mut()
        {
            out.insert(key.into(), json!(rate));
        }
    }
    Some(out)
}

const MODEL_FRAME: &[u8] = include_bytes!("models.dev.gen.json.zst");
const MODEL_BYTES: usize = include_bytes!("models.dev.json").len();
#[expect(
    clippy::expect_used,
    reason = "the models.dev subset is embedded at compile time and a test reads it"
)]
static MODELS: LazyLock<Value> = LazyLock::new(|| {
    let decoded = vis_codec::compression::decompress(MODEL_FRAME, MODEL_BYTES)
        .expect("compressed models.dev subset");
    serde_json::from_slice(&decoded).expect("pinned models.dev subset")
});

#[derive(Clone, Debug)]
pub struct Catalog(&'static LazyLock<Value>);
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
        let rows = &self.0[source];
        let normalized = id.replace('.', "-");
        let v = rows
            .get(id)
            .or_else(|| rows.get(&normalized))
            .unwrap_or(&Value::Null);
        let mut model = Model {
            name: id.into(),
            label: text(&v["name"]),
            family: text(&v["family"]),
            context: positive(&v["limit"]["context"]),
            input_limit: positive(&v["limit"]["input"]),
            output_limit: positive(&v["limit"]["output"]),
            tool_call: v["tool_call"].as_bool(),
            reasoning: v["reasoning"].as_bool(),
            input_modalities: strings(&v["modalities"]["input"]).collect(),
            output_modalities: strings(&v["modalities"]["output"]).collect(),
            knowledge_cutoff: text(&v["knowledge"]),
            release_date: text(&v["release_date"]),
            deprecated: v["status"] == "deprecated",
            ..Model::default()
        };
        let keys = ["input", "output", "cache_read", "cache_write"];
        let cost = &v["cost"];
        model.pricing = price(cost, keys, 1.0).map(|mut pricing| {
            if id.starts_with("claude-") {
                pricing["tiers"] = cost["tiers"]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .filter(|row| row["tier"]["type"] == "context")
                    .filter_map(|row| {
                        let above = positive(&row["tier"]["size"])?;
                        let mut tier = rates(row, keys, 1.0)?;
                        tier["above_tokens"] = json!(above);
                        Some(tier)
                    })
                    .collect();
            }
            pricing
        });
        model.effort_options = v["reasoning_options"]
            .as_array()
            .into_iter()
            .flatten()
            .filter(|v| v["type"] == "effort")
            .flat_map(|v| strings(&v["values"]))
            .collect();
        model.budget_tokens = v["reasoning_options"]
            .as_array()
            .into_iter()
            .flatten()
            .any(|v| v["type"] == "budget_tokens");
        seed(preset, &mut model);
        model.pricing_source = model.pricing.as_ref().map(|_| "catalog");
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
        m.input_modalities = ["text".into(), "image".into()].into();
        if p.id == "openai-codex" && m.name == "gpt-6.3-astra" {
            m.input_modalities.insert("audio".into());
        }
        m.output_modalities = ["text".into()].into();
        m.effort_options = ["low", "medium", "high", "xhigh", "max"]
            .into_iter()
            .map(str::to_owned)
            .collect();
        if m.name == "gpt-6-luna" {
            m.effort_options.insert(0, "none".into());
        }
        m.pricing = Some(
            json!({"input":rates[0],"output":rates[1],"cache_read":rates[2],"cache_write":rates[3],"tiers":[{"above_tokens":272_000,"input":wide[0],"output":wide[1],"cache_read":wide[2],"cache_write":wide[3]}]}),
        );
    }
}
