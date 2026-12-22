use serde_json::{Map, Value};
use vis_llm_providers::{
    catalog::{Catalog, Model},
    codec::ProviderFacts,
    ports::{Headers, LocalFuture},
    presets::{ApiStyle, AuthKind, Preset, effective_base, preset},
    router::{Provider, Tags},
};

#[derive(Clone, Debug, Default)]
pub struct TagsOwned {
    pub default_provider: Option<String>,
    pub default_model: Option<String>,
    pub fallback_provider: Option<String>,
    pub fallback_model: Option<String>,
}

impl TagsOwned {
    pub fn view(&self) -> Tags<'_> {
        Tags {
            default_provider: self.default_provider.as_deref(),
            default_model: self.default_model.as_deref(),
            fallback_provider: self.fallback_provider.as_deref(),
            fallback_model: self.fallback_model.as_deref(),
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct Configured {
    pub providers: Vec<Definition>,
    pub tags: TagsOwned,
}

impl Configured {
    /// Keep the first definition of each provider ID. Vis selects a provider by
    /// its first matching entry, so a repeated ID must not reach the fleet
    /// twice: the second row would offer models that its own definition never
    /// builds a request for.
    pub fn without_duplicate_ids(mut self) -> Self {
        let mut seen = std::collections::BTreeSet::new();
        self.providers.retain(|def| seen.insert(def.id.clone()));
        self
    }
}

#[derive(Clone, Default, PartialEq)]
pub struct Definition {
    pub id: String,
    pub project: bool,
    pub base_url: Option<String>,
    pub style: Option<ApiStyle>,
    pub models: Vec<Model>,
    pub extra_body: Map<String, Value>,
    pub extra_headers: Headers,
    pub responses_path: Option<String>,
    pub reasoning_level: Option<String>,
    pub reasoning_effort: Option<String>,
    pub network: Value,
}

impl core::fmt::Debug for Definition {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("Definition")
            .field("id", &self.id)
            .finish_non_exhaustive()
    }
}

#[derive(Clone, Default)]
pub struct Resolved {
    pub credential: Option<String>,
    pub account: Option<String>,
    pub token_base: Option<String>,
    pub copilot_oauth: Option<String>,
    pub cloud_project: Option<String>,
    pub style: Option<ApiStyle>,
    pub responses_path: Option<String>,
    pub headers: Option<Headers>,
}

impl core::fmt::Debug for Resolved {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("Resolved").finish_non_exhaustive()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CredentialError {
    Missing,
    ReauthenticationRequired,
    Unavailable,
}

impl CredentialError {
    pub const REAUTHENTICATION_MESSAGE: &'static str =
        "Your sign-in has expired or was revoked. Select Connect to sign in again.";
}

/// One sign-in of a provider kind. The first account of a kind is the primary.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Account {
    /// Vis account UUID. It never changes.
    pub id: String,
    /// Provider kind, as in settings: `openai-codex`.
    pub provider: String,
    /// Name the person gave the account.
    pub label: String,
    /// Account id that the provider reports. Display and duplicate checks only.
    pub provider_account: Option<String>,
    pub is_primary: bool,
}

pub trait Credentials {
    /// Check the original machine configuration before preset expansion or deduplication.
    fn permits_private_provider(&self, _provider: &Definition) -> bool {
        false
    }

    /// A rejected lease is given only for a forced refresh. Do not refresh it
    /// twice if another caller already replaced it.
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>>;

    /// The accounts of `provider`, primary first. Empty means one primary
    /// account that has no id, as for project or test credentials.
    fn accounts(&self, _provider: &str) -> Vec<Account> {
        Vec::new()
    }

    /// Credentials of one account of `provider`; `None` is the primary.
    fn resolve_account<'a>(
        &'a self,
        provider: &'a str,
        _account: Option<&'a str>,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        self.resolve(provider, rejected)
    }
}

impl Definition {
    pub fn preset_or_custom(&self) -> Preset {
        (!self.project)
            .then(|| preset(&self.id).copied())
            .flatten()
            .unwrap_or(Preset {
                id: "custom",
                label: "Custom",
                rank: None,
                base_url: "",
                style: self.style.unwrap_or(ApiStyle::Chat),
                auth: AuthKind::ApiKey,
                env: &[],
                defaults: &[],
                catalog: vis_llm_providers::presets::CatalogSource::ModelsDev(""),
                responses_path: None,
                headers: &[],
            })
    }

    pub fn style_for(&self, model: &Model) -> ApiStyle {
        self.preset_or_custom().model_style(
            &model.name,
            model.style.or(self.style),
            &model.endpoints,
        )
    }

    pub fn facts(&self, style: ApiStyle, resolved: &Resolved) -> ProviderFacts {
        let preset = self.preset_or_custom();
        let base = effective_base(
            preset,
            if self.project {
                resolved.token_base.as_deref().or(self.base_url.as_deref())
            } else {
                self.base_url.as_deref()
            },
            resolved.token_base.as_deref(),
        );
        let mut facts = preset.facts(
            Some(base),
            style,
            resolved.credential.as_deref(),
            resolved.account.as_deref(),
        );
        facts.provider.clone_from(&self.id);
        facts.extra_body.extend(self.extra_body.clone());
        facts.headers.extend(
            resolved
                .headers
                .as_ref()
                .unwrap_or(&self.extra_headers)
                .clone(),
        );
        if let Some(path) = resolved
            .responses_path
            .as_ref()
            .or(self.responses_path.as_ref())
        {
            facts.responses_path = Some(path.clone());
        }
        facts
    }

    pub fn row(&self, catalog: &Catalog, live: &[Model]) -> Provider {
        let preset = self.preset_or_custom();
        let seeds;
        let models = if self.models.is_empty() {
            seeds = preset
                .defaults
                .iter()
                .map(|name| Model::from_name(*name))
                .collect::<Vec<_>>();
            &seeds
        } else {
            &self.models
        };
        Provider {
            id: self.id.clone(),
            label: if preset.id == "custom" {
                self.id.clone()
            } else {
                preset.label.into()
            },
            base_url: self
                .base_url
                .clone()
                .or_else(|| (!preset.base_url.is_empty()).then(|| preset.base_url.into())),
            models: catalog.hydrate(preset, models, live),
            reachable: true,
            available: true,
            reasoning_level: self.reasoning_level.clone(),
            reasoning_effort: self.reasoning_effort.clone(),
            ..Provider::default()
        }
    }
}
