//! Preset data from the Vis picker and provider table.
use crate::{
    canonical::CacheTtl,
    codec::{Key, ProviderFacts},
    ports::{Header, Headers},
};
use serde::Serialize;
use serde_json::{Map, Value};
use vis_contract::{
    env::Var,
    open::fields_of,
    provider::{
        Billing, PresetApiStyle, ProviderAuthKind, ProviderPreset, ProviderPresets, RouterAuthKind,
    },
    turns::{CodexFastMode, CodexSpeed},
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CodexTier {
    Fast,
    UltraFast,
}

impl CodexTier {
    pub fn from_wire(tier: &Value) -> Option<Self> {
        let tier = tier.as_str()?;
        if tier.eq_ignore_ascii_case("priority") {
            Some(Self::Fast)
        } else if tier.eq_ignore_ascii_case("ultrafast") {
            Some(Self::UltraFast)
        } else {
            None
        }
    }

    pub fn requested(
        provider: &str,
        extras: Option<&Map<String, Value>>,
        mode: Option<&CodexFastMode>,
    ) -> Option<Self> {
        if provider != "openai-codex" {
            return None;
        }
        match mode {
            None => Self::from_wire(Key::ServiceTier.of(extras?)?),
            Some(CodexFastMode::Flag(true) | CodexFastMode::Text(CodexSpeed::Fast)) => {
                Some(Self::Fast)
            }
            Some(CodexFastMode::Text(CodexSpeed::Ultrafast)) => Some(Self::UltraFast),
            Some(CodexFastMode::Flag(false) | CodexFastMode::Text(CodexSpeed::Normal)) => None,
        }
    }

    /// Scope the caller's speed to Codex. Fallback routes keep their own defaults.
    pub fn merge_caller(
        provider: &str,
        extras: Option<&Map<String, Value>>,
        mode: Option<&CodexFastMode>,
        body: &mut Map<String, Value>,
    ) {
        for (key, value) in extras.into_iter().flatten() {
            if Key::MaxContextTokens.is(key) {
                continue;
            }
            if !Key::ServiceTier.is(key) || Self::from_wire(value).is_none() {
                body.insert(key.clone(), value.clone());
            }
        }
        if let Some(tier) = Self::requested(provider, extras, mode) {
            body.insert(Key::ServiceTier.wire().into(), tier.wire().into());
        }
    }

    pub const fn wire(self) -> &'static str {
        match self {
            Self::Fast => "priority",
            Self::UltraFast => "ultrafast",
        }
    }

    pub const fn cost_multiplier(self) -> f64 {
        match self {
            Self::Fast => 2.0,
            Self::UltraFast => 6.0,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ApiStyle {
    Chat,
    Messages,
    Responses,
    Gemini,
    CloudCode,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AuthKind {
    ApiKey,
    OAuth,
    Local,
}

impl AuthKind {
    pub const fn billing(self) -> Billing {
        match self {
            Self::ApiKey => Billing::Metered,
            Self::OAuth => Billing::Subscription,
            Self::Local => Billing::Local,
        }
    }
}

impl From<AuthKind> for ProviderAuthKind {
    fn from(kind: AuthKind) -> Self {
        match kind {
            AuthKind::ApiKey => Self::ApiKey,
            AuthKind::OAuth => Self::Oauth,
            AuthKind::Local => Self::None,
        }
    }
}

impl From<AuthKind> for RouterAuthKind {
    fn from(kind: AuthKind) -> Self {
        match kind {
            AuthKind::ApiKey => Self::ApiKey,
            AuthKind::OAuth => Self::Oauth,
            AuthKind::Local => Self::None,
        }
    }
}

impl ApiStyle {
    /// The word of a preset. Clients take a preset without a word as `openai-compatible-chat`.
    const fn preset_word(self) -> Option<PresetApiStyle> {
        match self {
            Self::Chat => None,
            Self::Messages => Some(PresetApiStyle::Anthropic),
            Self::Responses => Some(PresetApiStyle::OpenaiCompatibleResponses),
            Self::Gemini => Some(PresetApiStyle::Gemini),
            Self::CloudCode => Some(PresetApiStyle::CloudCode),
        }
    }

    pub const fn wire(self) -> &'static str {
        match self {
            Self::Chat => "openai-compatible-chat",
            Self::Messages => "anthropic",
            Self::Responses => "openai-compatible-responses",
            Self::Gemini => "gemini",
            Self::CloudCode => "cloud-code",
        }
    }

    /// The API that a person names in a configuration. `config.json` `/$defs/apiStyle` has the
    /// words. Cloud Code is not in it, because only a built-in provider uses that API.
    pub fn from_word(word: &str) -> Option<Self> {
        Some(match word.to_ascii_lowercase().replace('_', "-").as_str() {
            "openai"
            | "openai-chat"
            | "openai-compatible"
            | "openai-compatible-chat"
            | "chat"
            | "chat-completions" => Self::Chat,
            "openai-responses" | "openai-compatible-responses" | "responses" => Self::Responses,
            "anthropic" | "anthropic-messages" | "claude" | "messages" => Self::Messages,
            "gemini" | "google" | "google-gemini" => Self::Gemini,
            "cloud-code" => Self::CloudCode,
            _ => return None,
        })
    }
}

pub fn effective_style(
    declared: Option<ApiStyle>,
    compatibility: Option<ApiStyle>,
    runtime: Option<ApiStyle>,
    template: Option<ApiStyle>,
    responses_path: Option<&str>,
) -> ApiStyle {
    declared
        .or(compatibility)
        .or(runtime)
        .or(template)
        .or_else(|| {
            responses_path
                .filter(|s| !s.trim().is_empty())
                .map(|_| ApiStyle::Responses)
        })
        .unwrap_or(ApiStyle::Chat)
}

pub fn effective_base<'a>(
    preset: Preset,
    explicit: Option<&'a str>,
    token: Option<&'a str>,
) -> &'a str {
    let explicit = explicit
        .map(|s| s.trim().trim_end_matches('/'))
        .filter(|s| !s.is_empty());
    let token = token
        .map(|s| s.trim().trim_end_matches('/'))
        .filter(|s| !s.is_empty());
    match explicit {
        Some(base) if base != preset.base_url => base,
        _ => token.or(explicit).unwrap_or(preset.base_url),
    }
}

/// How Vis asks LM Studio to choose the words.
#[derive(Serialize)]
struct Sampling {
    temperature: f64,
    top_p: f64,
    top_k: u64,
    min_p: f64,
    presence_penalty: f64,
}

/// The preset IDs in the order of the list.
pub fn registered_ids() -> impl Iterator<Item = &'static str> {
    PRESETS.iter().map(|preset| preset.id)
}

/// The providers that a person can add.
pub fn picker(configured: &[&str]) -> ProviderPresets {
    let presets = PRESETS.iter().filter(|p| !configured.contains(&p.id));
    let presets = presets.map(|p| ProviderPreset {
        id: p.id.into(),
        label: p.label.into(),
        auth_kind: p.auth.into(),
        is_local: p.auth == AuthKind::Local,
        models: p.defaults.iter().map(|&model| model.into()).collect(),
        base_url: p.base_url.into(),
        api_style: p.style.preset_word(),
    });
    ProviderPresets {
        presets: presets.collect(),
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CatalogSource {
    ModelsDev(&'static str),
    Codex,
    Copilot,
    OpenRouter,
    Ollama,
    LmStudio,
    CloudCode,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Preset {
    pub id: &'static str,
    pub label: &'static str,
    pub rank: Option<u8>,
    pub base_url: &'static str,
    pub style: ApiStyle,
    pub auth: AuthKind,
    pub env: &'static [Var],
    pub defaults: &'static [&'static str],
    pub catalog: CatalogSource,
    pub responses_path: Option<&'static str>,
    pub headers: &'static [(Header, &'static str)],
}

const COPILOT_HEADERS: &[(Header, &str)] = &[
    (Header::EditorVersion, "vscode/1.100.0"),
    (Header::EditorPluginVersion, "copilot-chat/0.26.7"),
    (Header::CopilotIntegrationId, "vscode-chat"),
    (Header::UserAgent, "GitHubCopilotChat/0.26.7"),
];

/// Newest and strongest first; the picker lists them in this order.
const CLAUDE_MODELS: &[&str] = &[
    "claude-fable-5-2",
    "claude-opus-5-6",
    "claude-sonnet-5-6",
    "claude-opus-5-5",
    "claude-sonnet-5-5",
    "claude-haiku-5-5",
];

const fn api(
    id: &'static str,
    label: &'static str,
    base_url: &'static str,
    style: ApiStyle,
    env: &'static [Var],
    defaults: &'static [&'static str],
) -> Preset {
    Preset {
        id,
        label,
        base_url,
        style,
        env,
        defaults,
        rank: None,
        auth: AuthKind::ApiKey,
        catalog: CatalogSource::ModelsDev(id),
        responses_path: None,
        headers: &[],
    }
}

pub const PRESETS: &[Preset] = &[
    Preset {
        id: "openai",
        label: "OpenAI",
        rank: Some(0),
        base_url: "https://api.openai.com/v1",
        style: ApiStyle::Chat,
        auth: AuthKind::ApiKey,
        env: &[Var::OpenaiApiKey],
        defaults: &[
            "gpt-6.3-astra",
            "gpt-6.2-astra",
            "gpt-6.2-sol",
            "gpt-6-luna",
        ],
        catalog: CatalogSource::ModelsDev("openai"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "anthropic",
        label: "Anthropic (API Key)",
        rank: Some(1),
        base_url: "https://api.anthropic.com/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::ApiKey,
        env: &[Var::AnthropicApiKey],
        defaults: CLAUDE_MODELS,
        catalog: CatalogSource::ModelsDev("anthropic"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "anthropic-coding-plan",
        label: "Anthropic (Subscription)",
        rank: Some(2),
        base_url: "https://api.anthropic.com/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::OAuth,
        env: &[],
        defaults: CLAUDE_MODELS,
        catalog: CatalogSource::ModelsDev("anthropic"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "openai-codex",
        label: "OpenAI (Subscription)",
        rank: Some(3),
        base_url: "https://chatgpt.com/backend-api",
        style: ApiStyle::Responses,
        auth: AuthKind::OAuth,
        env: &[],
        defaults: crate::catalog::CODEX_MODELS,
        catalog: CatalogSource::Codex,
        responses_path: Some("/codex/responses"),
        headers: &[],
    },
    Preset {
        id: "github-copilot",
        label: "GitHub Copilot",
        rank: Some(4),
        base_url: "https://api.individual.githubcopilot.com/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::OAuth,
        env: &[Var::CopilotGithubToken, Var::GhToken, Var::GithubToken],
        defaults: &[
            "claude-opus-5.5",
            "claude-sonnet-5.5",
            "claude-haiku-5.5",
            "claude-fable-5.2",
            "gpt-6.2-sol",
            "gpt-6.2-astra",
            "gpt-6-luna",
            "gpt-5.6-terra",
        ],
        catalog: CatalogSource::Copilot,
        responses_path: Some("/responses"),
        headers: COPILOT_HEADERS,
    },
    Preset {
        id: "zai",
        label: "Z.ai (Pass)",
        rank: Some(5),
        base_url: "https://api.z.ai/api/anthropic/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::ApiKey,
        env: &[Var::ZaiApiKey],
        defaults: &[
            "glm-5.3-flash",
            "glm-5.3",
            "glm-5.3-flashx",
            "glm-5-turbo",
            "glm-5v-turbo",
        ],
        catalog: CatalogSource::ModelsDev("zai"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "zai-coding-plan",
        label: "Z.ai (Coding Plan)",
        rank: Some(6),
        base_url: "https://api.z.ai/api/anthropic/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::ApiKey,
        env: &[Var::ZaiCodingApiKey],
        defaults: &[
            "glm-5.3-flash",
            "glm-5.4",
            "glm-5.3",
            "glm-5.3-flashx",
            "glm-5-turbo",
            "glm-5v-turbo",
        ],
        catalog: CatalogSource::ModelsDev("zai"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "alibaba-coding-plan",
        label: "Alibaba (Coding Plan)",
        rank: Some(7),
        base_url: "https://coding-intl.dashscope.aliyuncs.com/v1",
        style: ApiStyle::Chat,
        auth: AuthKind::ApiKey,
        env: &[Var::AlibabaCodingPlanApiKey],
        defaults: &[
            "qwen3.7-max",
            "qwen3.7-plus",
            "qwen3.6-plus",
            "qwen3.6-flash",
            "glm-5",
        ],
        catalog: CatalogSource::ModelsDev("alibaba-coding-plan"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "alibaba-token-plan",
        label: "Alibaba (Token Plan)",
        rank: Some(8),
        base_url: "https://token-plan.ap-southeast-1.maas.aliyuncs.com/compatible-mode/v1",
        style: ApiStyle::Chat,
        auth: AuthKind::ApiKey,
        env: &[Var::AlibabaTokenPlanApiKey],
        defaults: &[
            "qwen3.8-max",
            "qwen3.7-max",
            "qwen3.7-plus",
            "qwen3.6-flash",
            "glm-5.3",
            "deepseek-v4-pro",
        ],
        catalog: CatalogSource::ModelsDev("alibaba-token-plan"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "openrouter",
        label: "OpenRouter",
        rank: Some(9),
        base_url: "https://openrouter.ai/api/v1",
        style: ApiStyle::Chat,
        auth: AuthKind::ApiKey,
        env: &[Var::OpenrouterApiKey],
        defaults: &[
            "z-ai/glm-5.3",
            "deepseek/deepseek-v4-pro",
            "anthropic/claude-sonnet-5",
            "openai/gpt-6-astra",
            "google/gemini-3.8-flash",
        ],
        catalog: CatalogSource::OpenRouter,
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "ollama",
        label: "Ollama",
        rank: Some(10),
        base_url: "http://localhost:11434/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::Local,
        env: &[],
        defaults: &[],
        catalog: CatalogSource::Ollama,
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "lmstudio",
        label: "LM Studio",
        rank: Some(11),
        base_url: "http://localhost:1234/v1",
        style: ApiStyle::Messages,
        auth: AuthKind::Local,
        env: &[],
        defaults: &[],
        catalog: CatalogSource::LmStudio,
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "antigravity",
        label: "Google Antigravity (OAuth)",
        rank: Some(12),
        base_url: "https://daily-cloudcode-pa.googleapis.com",
        style: ApiStyle::CloudCode,
        auth: AuthKind::OAuth,
        env: &[],
        defaults: &[
            "gemini-4-hydrogen-high",
            "gemini-3.8-flash-medium",
            "claude-opus-4-6-thinking",
        ],
        catalog: CatalogSource::CloudCode,
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "mistral",
        label: "Mistral",
        rank: None,
        base_url: "https://api.mistral.ai/v1",
        style: ApiStyle::Chat,
        auth: AuthKind::ApiKey,
        env: &[Var::MistralApiKey],
        defaults: &[
            "mistral-large-latest",
            "mistral-medium-latest",
            "mistral-small-latest",
            "codestral-latest",
        ],
        catalog: CatalogSource::ModelsDev("mistral"),
        responses_path: None,
        headers: &[],
    },
    Preset {
        id: "opencode-go",
        label: "OpenCode Go",
        rank: None,
        base_url: "https://opencode.ai/zen/go/v1",
        style: ApiStyle::Chat,
        auth: AuthKind::ApiKey,
        env: &[Var::OpencodeApiKey],
        defaults: &[
            "kimi-k3",
            "kimi-k2.7-code",
            "kimi-k2.6",
            "qwen3.8-max",
            "qwen3.8-flash",
            "qwen3.7-max",
            "qwen3.7-plus",
            "qwen3.6-plus",
            "glm-5.3",
            "glm-5.3-flash",
            "glm-5.1",
            "deepseek-v4.1-flash",
            "deepseek-v4-pro",
            "deepseek-v4-flash",
            "minimax-m3",
            "longcat-2.0",
            "mimo-v2.6-pro",
            "mimo-v2.6-flash",
            "hy3",
            "muse-spark-1.3-contributor",
            "muse-spark-1.2-contributor",
            "gpt-5.6-luna",
            "grok-4.6",
            "deepseek-v4-flash-vision-exp",
            "deepseek-flash",
            "minimax-m2.7",
        ],
        catalog: CatalogSource::ModelsDev("opencode-go"),
        responses_path: None,
        headers: &[],
    },
    api(
        "deepseek",
        "DeepSeek",
        "https://api.deepseek.com",
        ApiStyle::Chat,
        &[Var::DeepseekApiKey],
        &["deepseek-v4-pro", "deepseek-flash"],
    ),
    api(
        "minimax",
        "MiniMax",
        "https://api.minimax.io/anthropic/v1",
        ApiStyle::Messages,
        &[Var::MinimaxApiKey],
        &["MiniMax-M4", "MiniMax-M3.1-Flash"],
    ),
    api(
        "moonshotai",
        "Moonshot AI",
        "https://api.moonshot.ai/v1",
        ApiStyle::Chat,
        &[Var::MoonshotApiKey],
        &["kimi-k3.1-pro", "kimi-k3"],
    ),
    api(
        "kimi-code-plan-global",
        "Kimi Code",
        "https://api.kimi.ai/coding/v1",
        ApiStyle::Chat,
        &[Var::KimiApiKey],
        &["kimi-for-coding", "k3.1-pro"],
    ),
    api(
        "xai",
        "xAI",
        "https://api.x.ai/v1",
        ApiStyle::Chat,
        &[Var::XaiApiKey],
        &["grok-4.7", "grok-4.6"],
    ),
    api(
        "opencode",
        "OpenCode Zen",
        "https://opencode.ai/inference/openai/v1",
        ApiStyle::Chat,
        &[Var::OpencodeZenApiKey],
        &["deepseek-v4-pro", "qwen3.8-max"],
    ),
    api(
        "minimax-coding-plan",
        "MiniMax Coding Plan",
        "https://api.minimax.io/anthropic/v1",
        ApiStyle::Messages,
        &[Var::MinimaxCodingPlanApiKey],
        &["MiniMax-M4", "MiniMax-M3.1-Flash"],
    ),
    api(
        "xiaomi",
        "Xiaomi MiMo",
        "https://api.xiaomimimo.com/v1",
        ApiStyle::Chat,
        &[Var::XiaomiApiKey],
        &["mimo-v2.6-pro", "mimo-v2.6-flash"],
    ),
    api(
        "alibaba",
        "Alibaba Cloud (Qwen)",
        "https://dashscope-intl.aliyuncs.com/compatible-mode/v1",
        ApiStyle::Chat,
        &[Var::DashscopeApiKey],
        &["qwen4-max", "qwen4-35b-a3b"],
    ),
    api(
        "groq",
        "Groq",
        "https://api.groq.com/openai/v1",
        ApiStyle::Chat,
        &[Var::GroqApiKey],
        &["openai/gpt-oss-120b", "openai/gpt-oss-20b"],
    ),
    api(
        "cerebras",
        "Cerebras",
        "https://api.cerebras.ai/v1",
        ApiStyle::Chat,
        &[Var::CerebrasApiKey],
        &["gpt-oss-120b", "qwen-3.8-27b"],
    ),
    api(
        "fireworks-ai",
        "Fireworks AI",
        "https://api.fireworks.ai/inference/v1",
        ApiStyle::Chat,
        &[Var::FireworksApiKey],
        &[
            "accounts/fireworks/models/kimi-k3p1-pro",
            "accounts/fireworks/models/kimi-k3",
        ],
    ),
    api(
        "togetherai",
        "Together AI",
        "https://api.together.xyz/v1",
        ApiStyle::Chat,
        &[Var::TogetherApiKey],
        &["moonshotai/Kimi-K3.1-Pro", "moonshotai/Kimi-K3"],
    ),
    api(
        "sambanova",
        "SambaNova",
        "https://api.sambanova.ai/v1",
        ApiStyle::Chat,
        &[Var::SambanovaApiKey],
        &["GLM-5.3", "gpt-oss-120b"],
    ),
    api(
        "vercel",
        "Vercel AI Gateway",
        "https://ai-gateway.vercel.sh/v1",
        ApiStyle::Chat,
        &[Var::AiGatewayApiKey],
        &["moonshotai/kimi-k3.1-pro", "moonshotai/kimi-k3"],
    ),
    api(
        "huggingface",
        "Hugging Face Inference Providers",
        "https://router.huggingface.co/v1",
        ApiStyle::Chat,
        &[Var::HfToken],
        &["deepseek-ai/DeepSeek-V4-Pro", "openai/gpt-oss-120b"],
    ),
    api(
        "nvidia",
        "NVIDIA NIM",
        "https://integrate.api.nvidia.com/v1",
        ApiStyle::Chat,
        &[Var::NvidiaApiKey],
        &["moonshotai/kimi-k3.1-pro", "qwen/qwen4-35b-a3b"],
    ),
    api(
        "cloudflare-ai-gateway",
        "Cloudflare AI Gateway",
        "https://gateway.ai.cloudflare.com/v1/{account}/{gateway}/compat",
        ApiStyle::Chat,
        &[],
        &["deepseek/deepseek-v4-pro", "moonshotai/kimi-k3"],
    ),
    api(
        "cohere",
        "Cohere",
        "https://api.cohere.ai/compatibility/v1",
        ApiStyle::Chat,
        &[Var::CohereApiKey],
        &["command-a-plus-05-2026", "command-a-03-2025"],
    ),
    api(
        "deepinfra",
        "DeepInfra",
        "https://api.deepinfra.com/v1/openai",
        ApiStyle::Chat,
        &[Var::DeepinfraApiKey],
        &["deepseek-ai/DeepSeek-V4-Pro", "openai/gpt-oss-120b"],
    ),
    api(
        "siliconflow",
        "SiliconFlow",
        "https://api.siliconflow.com/v1",
        ApiStyle::Chat,
        &[Var::SiliconflowApiKey],
        &["zai-org/GLM-5.3", "deepseek-ai/DeepSeek-V4-Pro-0813"],
    ),
    Preset {
        responses_path: Some("/agent"),
        ..api(
            "perplexity-agent",
            "Perplexity Agent",
            "https://api.perplexity.ai/v1",
            ApiStyle::Responses,
            &[Var::PerplexityApiKey],
            &["xai/grok-4.7", "anthropic/claude-sonnet-5-5"],
        )
    },
];

pub fn preset(id: &str) -> Option<&'static Preset> {
    PRESETS.iter().find(|p| p.id == id)
}

/// The tier for the provider's explicit cache. Continuation providers have no tier to warm.
pub fn prompt_cache_ttl(provider: &str) -> Option<CacheTtl> {
    match provider {
        "openai-codex" => None,
        "anthropic" | "anthropic-coding-plan" => Some(CacheTtl::OneHour),
        _ => Some(CacheTtl::FiveMinutes),
    }
}

/// Whether Vis gives the prefix of a session 5-minute marks here and refreshes them. That
/// needs the list price: nobody knows how a plan counts a refresh. To let the plan follow,
/// add `anthropic-coding-plan`.
pub fn refreshes_short_marks(provider: &str) -> bool {
    provider == "anthropic"
}

impl Preset {
    pub fn model_style(
        self,
        name: &str,
        declared: Option<ApiStyle>,
        endpoints: &[String],
    ) -> ApiStyle {
        if let Some(style) = declared {
            return style;
        }
        let name = name.to_ascii_lowercase();
        match self.id {
            "opencode-go" if name.contains("qwen") || name.contains("minimax") => {
                ApiStyle::Messages
            }
            "github-copilot"
                if endpoints
                    .iter()
                    .any(|e| matches!(e.as_str(), "/v1/messages" | "/messages"))
                    || (endpoints.is_empty() && name.starts_with("claude")) =>
            {
                ApiStyle::Messages
            }
            "github-copilot"
                if endpoints
                    .iter()
                    .any(|e| matches!(e.as_str(), "/responses" | "/v1/responses"))
                    || (endpoints.is_empty() && name.starts_with("gpt")) =>
            {
                ApiStyle::Responses
            }
            "github-copilot" if !endpoints.is_empty() => ApiStyle::Chat,
            _ => self.style,
        }
    }

    /// Add inference headers for a resolved credential. `credential` is the lease, not the GitHub OAuth token.
    pub fn facts(
        self,
        base: Option<&str>,
        style: ApiStyle,
        credential: Option<&str>,
        account: Option<&str>,
    ) -> ProviderFacts {
        let mut headers: Headers = self.headers.iter().copied().collect();
        if let Some(key) = credential
            .filter(|s| !s.trim().is_empty())
            .or_else(|| (self.auth == AuthKind::Local).then_some(self.id))
        {
            if self.id == "cloudflare-ai-gateway" {
                headers.insert(Header::CfAigAuthorization, format!("Bearer {key}"));
            } else if self.auth != AuthKind::OAuth && style == ApiStyle::Messages {
                headers.insert(Header::ApiKey, key.to_owned());
            } else if style == ApiStyle::Gemini && self.auth != AuthKind::OAuth {
                headers.insert(Header::GoogApiKey, key.to_owned());
            } else {
                headers.insert(Header::Authorization, format!("Bearer {key}"));
            }
        }
        if self.id == "openai-codex"
            && let Some(account) = account
        {
            headers.insert(Header::ChatgptAccountId, account.to_owned());
        }
        let oauth_claude = self.id == "anthropic-coding-plan"
            && credential.is_some_and(|s| s.contains("sk-ant-oat"));
        if oauth_claude {
            headers.extend([
                (Header::BrowserAccess, "true"),
                (Header::UserAgent, "claude-cli/2.1.322"),
                (Header::App, "cli"),
                (Header::Accept, "application/json"),
            ]);
        }
        let mut facts = ProviderFacts {
            provider: self.id.into(),
            base_url: base
                .unwrap_or(self.base_url)
                .trim()
                .trim_end_matches('/')
                .into(),
            headers,
            codex: self.id == "openai-codex",
            responses_path: self.responses_path.map(str::to_owned),
            disable_explicit_cache: self.auth == AuthKind::Local,
            anthropic_identity: oauth_claude
                .then(|| "You are Claude Code, Anthropic's official CLI for Claude.".into()),
            ..ProviderFacts::default()
        };
        if self.id == "lmstudio" {
            facts.extra_body = fields_of(Sampling {
                temperature: 0.6,
                top_p: 0.95,
                top_k: 20,
                min_p: 0.0,
                presence_penalty: 1.5,
            });
        }
        facts
    }
}
