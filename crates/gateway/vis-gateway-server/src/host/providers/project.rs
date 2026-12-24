//! Convert approved declarations into scoped fleet rows and inference leases.
use super::*;
use crate::host::runtime::provider_scope::Lease;
use serde::Deserialize;
use serde_json::Map;
use vis_contract::{
    foreign::{self, count, fields, filled, flag, object, trimmed, words},
    provider::ReportStatus,
};
use vis_gateway_core::{
    extensions::{ProviderBindings, ProviderCallback},
    services::Probe,
};
use vis_llm::{CredentialError, Credentials, Definition, Resolved};
use vis_llm_providers::{
    catalog::Catalog,
    limits,
    ports::{BoxFuture, Headers},
    presets::{ApiStyle, AuthKind},
};

/// The registration of a provider in an extension.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Declaration {
    #[serde(deserialize_with = "trimmed")]
    id: Option<String>,
    #[serde(deserialize_with = "filled")]
    label: Option<String>,
    #[serde(deserialize_with = "flag")]
    is_managed: Option<bool>,
    #[serde(deserialize_with = "fields")]
    callbacks: Option<Map<String, Value>>,
    #[serde(deserialize_with = "object")]
    preset: Preset,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Preset {
    #[serde(deserialize_with = "words")]
    default_models: Vec<String>,
    #[serde(deserialize_with = "trimmed")]
    base_url: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    api_style: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    responses_path: Option<String>,
    #[serde(deserialize_with = "fields")]
    llm_headers: Option<Map<String, Value>>,
    #[serde(deserialize_with = "fields")]
    extra_body: Option<Map<String, Value>>,
}

impl Declaration {
    fn of(lease: &Lease, id: &str) -> Option<Self> {
        lease.provider(id).map(foreign::view)
    }

    fn has(&self, slot: &str) -> bool {
        let callbacks = self.callbacks.as_ref();
        callbacks.is_some_and(|callbacks| callbacks.contains_key(slot))
    }
}

/// A model that the `enrich_models` callback of a provider describes.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Enriched {
    #[serde(deserialize_with = "trimmed")]
    name: Option<String>,
    #[serde(deserialize_with = "count")]
    context: Option<u64>,
    #[serde(deserialize_with = "flag")]
    is_tools_supported: Option<bool>,
    #[serde(deserialize_with = "flag")]
    is_vision_supported: Option<bool>,
    /// The options of the model.
    #[serde(deserialize_with = "fields")]
    extra: Option<Map<String, Value>>,
}

impl Enriched {
    /// The API style in the options. `Err` when Vis does not know it.
    fn api_style(&self) -> Result<Option<String>, ()> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Extra {
            api_style: Option<Value>,
        }
        let extra: Extra = self.extra.as_ref().map(foreign::view).unwrap_or_default();
        let Some(given) = extra.api_style else {
            return Ok(None);
        };
        let name = given.as_str().map(str::trim).ok_or(())?;
        style(name).map(|_| Some(name.to_owned())).ok_or(())
    }

    fn model(self, api_style: Option<String>) -> Option<ConfiguredModel> {
        let options: ModelOptions = self.extra.map(foreign::view).unwrap_or_default();
        Some(ConfiguredModel {
            name: self.name?,
            context: self.context,
            api_style,
            options: ModelOptions {
                is_tools_supported: self.is_tools_supported.or(options.is_tools_supported),
                is_vision_supported: self.is_vision_supported.or(options.is_vision_supported),
                ..options
            },
            ..ConfiguredModel::default()
        })
    }
}

/// The answer of a token callback. The token is secret, so it has no `Debug`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Token {
    #[serde(deserialize_with = "trimmed")]
    token: Option<String>,
    api_url: Option<Value>,
    #[serde(deserialize_with = "trimmed")]
    api_style: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    responses_path: Option<String>,
    #[serde(deserialize_with = "fields")]
    llm_headers: Option<Map<String, Value>>,
}

fn style(name: &str) -> Option<ApiStyle> {
    match name {
        "openai" | "chat" | "openai-compatible-chat" => Some(ApiStyle::Chat),
        "anthropic" | "messages" => Some(ApiStyle::Messages),
        "openai-responses" | "responses" | "openai-compatible-responses" => {
            Some(ApiStyle::Responses)
        }
        "gemini" => Some(ApiStyle::Gemini),
        _ => None,
    }
}

fn endpoint(url: &str) -> Option<&str> {
    if url.len() > 2048 || url.contains(['#', '?', '\\', ' ', '\r', '\n', '\t']) {
        return None;
    }
    let (scheme, address) = url.split_once("://")?;
    let authority = address.split('/').next()?;
    if authority.is_empty() || authority.contains(['@', '%']) {
        return None;
    }
    let loopback = ["127.0.0.1", "localhost", "[::1]"].into_iter().any(|host| {
        authority == host
            || authority
                .strip_prefix(host)
                .and_then(|tail| tail.strip_prefix(':'))
                .is_some_and(|port| port.parse::<u16>().is_ok())
    });
    (scheme == "https" || scheme == "http" && loopback).then_some(url)
}

fn is_response_path(path: &str) -> bool {
    path.starts_with('/') && !path.starts_with("//") && !path.contains(['#', '?', '\\', '\r', '\n'])
}

fn headers(given: &Map<String, Value>) -> Headers {
    let headers = given.iter().filter_map(|(name, value)| {
        let name = name.to_ascii_lowercase();
        let value = value.as_str()?;
        if !name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-')
            || matches!(
                name.as_str(),
                "host"
                    | "content-length"
                    | "transfer-encoding"
                    | "connection"
                    | "proxy-authorization"
            )
            || value.bytes().any(|b| b.is_ascii_control())
        {
            return None;
        }
        Some((name, value.into()))
    });
    headers.take(24).collect()
}

async fn inspect(
    lease: &Lease,
    id: &str,
    callback: ProviderCallback,
    probe: Probe,
) -> Option<Value> {
    if !Declaration::of(lease, id)?.has(callback.slot()) {
        return None;
    }
    let cached = lease.cached(id, callback);
    // A cached answer has no age, so a recent check is not known here.
    let is_live = matches!(probe, Probe::Recent | Probe::All);
    if probe != Probe::None && (cached.is_none() || is_live) {
        lease.call(id, callback).await.ok().or(cached)
    } else {
        cached
    }
}

/// The models of an answer. None of them when one has an API style that Vis does not know.
fn enriched_models(answer: Option<&Value>) -> Vec<ConfiguredModel> {
    let rows = answer.and_then(Value::as_array).into_iter().flatten();
    let models = rows.map(|row| {
        let row: Enriched = foreign::view(row);
        row.api_style().map(|api_style| row.model(api_style))
    });
    let models: Vec<_> = models.collect::<Result<_, _>>().unwrap_or_default();
    models.into_iter().take(256).flatten().collect()
}

fn definition(declared: Declaration, enrich: Option<&Value>) -> Option<Definition> {
    let preset = declared.preset;
    let names = preset.default_models.iter().map(|name| name.trim());
    let models = names
        .filter(|name| !name.is_empty())
        .map(|name| ConfiguredModel {
            name: name.into(),
            ..ConfiguredModel::default()
        });
    let mut entry = ConfiguredProvider {
        id: declared.id?,
        models: models.take(256).collect(),
        ..ConfiguredProvider::default()
    };
    for model in enriched_models(enrich) {
        let mut known = entry.models.iter_mut();
        if let Some(prior) = known.find(|prior| prior.name == model.name) {
            *prior = model;
        } else {
            entry.models.push(model);
        }
    }
    let mut def = entry.definition();
    def.project = true;
    def.base_url = preset
        .base_url
        .as_deref()
        .and_then(endpoint)
        .map(str::to_owned);
    def.style = preset.api_style.as_deref().and_then(style);
    def.responses_path = preset.responses_path.filter(|path| is_response_path(path));
    def.extra_headers = preset.llm_headers.as_ref().map(headers).unwrap_or_default();
    def.extra_body = preset.extra_body.unwrap_or_default();
    Some(def)
}

async fn inspected_definition(lease: &Lease, id: &str, probe: Probe) -> Option<Definition> {
    let declaration = Declaration::of(lease, id)?;
    let models = inspect(lease, id, ProviderCallback::EnrichModels, probe).await;
    definition(declaration, models.as_ref())
}

pub(in crate::host) async fn fleet(
    lease: &Lease,
    probe: Probe,
) -> Vec<vis_llm::native::ProjectProviderRow> {
    let mut rows = Vec::new();
    let catalog = Catalog::default();
    for id in lease.ids() {
        let Some(declaration) = Declaration::of(lease, id) else {
            continue;
        };
        let status = inspect(lease, id, ProviderCallback::Status, probe).await;
        let quota = inspect(lease, id, ProviderCallback::Limits, probe).await;
        let Some(def) = inspected_definition(lease, id, probe).await else {
            continue;
        };
        let mut provider = def.row(&catalog, &[]);
        let auth = declaration.has("auth_fn").then_some(AuthKind::OAuth);
        provider.label = declaration.label.unwrap_or_else(|| id.to_owned());
        provider.managed = declaration.is_managed == Some(true);
        let status = vis_llm::native::bound_status(status.as_ref());
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .ok()
            .and_then(|d| d.as_millis().try_into().ok())
            .unwrap_or_default();
        rows.push(vis_llm::native::ProjectProviderRow {
            provider,
            auth,
            status,
            limits: if quota.is_some() {
                vis_llm::native::bound_limits(id, quota.as_ref(), now)
            } else {
                limits::empty_report(id, ReportStatus::Unsupported, 0)
            },
        });
    }
    if !lease.live() {
        rows.clear();
    }
    rows
}

pub(in crate::host) async fn driver(
    host: &Arc<crate::host::runtime::Installed>,
    base: &vis_llm::ModelDriver,
    project: &str,
    lease: Arc<Lease>,
) -> vis_llm::ModelDriver {
    let mut definitions = Vec::new();
    for id in lease.ids() {
        if let Some(def) = inspected_definition(&lease, id, Probe::Changed).await {
            definitions.push(def);
        }
    }
    if definitions.is_empty() || !lease.live() {
        base.clone()
    } else {
        base.scoped(
            project,
            definitions,
            Arc::new(ScopedCredentials {
                host: Arc::downgrade(host),
                lease: vis_codec::lock::Lock::new(lease),
                gate: Default::default(),
            }),
        )
    }
}

struct ScopedCredentials {
    host: std::sync::Weak<crate::host::runtime::Installed>,
    lease: vis_codec::lock::Lock<Arc<Lease>>,
    gate: tokio::sync::Mutex<()>,
}

impl ScopedCredentials {
    /// The lease of the session. A reload ends it, so a running turn takes the new one.
    async fn lease(&self) -> Result<Arc<Lease>, CredentialError> {
        let held = self.lease.lock().clone();
        if held.live() {
            return Ok(held);
        }
        let host = self.host.upgrade().ok_or(CredentialError::Unavailable)?;
        let next = host.provider_scope(held.session(), true).await;
        let next = next.ok().flatten().ok_or(CredentialError::Unavailable)?;
        self.lease.replace(next.clone());
        Ok(next)
    }
}

pub(in crate::host) fn credential(value: &Value) -> Option<Resolved> {
    let answer: Token = foreign::view(value);
    let token = answer.token?;
    if token.bytes().any(|b| b.is_ascii_control()) {
        return None;
    }
    let token_base = match &answer.api_url {
        Some(url) => Some(endpoint(url.as_str()?.trim())?.to_owned()),
        None => None,
    };
    Some(Resolved {
        credential: Some(token),
        token_base,
        style: answer.api_style.as_deref().and_then(style),
        responses_path: answer.responses_path.filter(|path| is_response_path(path)),
        headers: answer.llm_headers.as_ref().map(headers),
        ..Resolved::default()
    })
}

impl Credentials for ScopedCredentials {
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async move {
            let _guard = self.gate.lock().await;
            let first = self.read(id, rejected).await;
            // A reload can end the lease in the middle of a call.
            if first.is_err() && !self.lease.lock().live() {
                return self.read(id, rejected).await;
            }
            first
        })
    }
}

impl ScopedCredentials {
    fn read<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async move {
            let lease = self.lease().await?;
            let declaration = Declaration::of(&lease, id).ok_or(CredentialError::Unavailable)?;
            let bound = |slot: &str| declaration.has(slot);
            let read = async || {
                for slot in ["get_token_fn", "detect_fn"] {
                    if bound(slot)
                        && let Ok(value) = lease.invoke(id, slot, Vec::new()).await
                        && let Some(result) = credential(&value)
                    {
                        return Some(result);
                    }
                }
                None
            };
            if let Some(known) = read().await
                && known.credential.as_deref() != rejected
            {
                return Ok(known);
            }
            if rejected.is_none()
                && lease
                    .first_use_auth(id)
                    .await
                    .map_err(|_| CredentialError::Unavailable)?
                && let Some(known) = read().await
            {
                return Ok(known);
            }
            if rejected.is_some() && bound("refresh_token_fn") {
                let arguments = vec![Value::from(rejected)];
                if let Ok(value) = lease.invoke(id, "refresh_token_fn", arguments).await
                    && let Some(result) = credential(&value)
                {
                    return Ok(result);
                }
            }
            Err(CredentialError::Missing)
        })
    }
}
