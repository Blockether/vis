//! Convert approved declarations into scoped fleet rows and inference leases.
use super::*;
use crate::host::runtime::provider_scope::Lease;
use serde::{Deserialize, Deserializer};
use serde_json::Map;
use vis_contract::{
    config::{ConfiguredModel, ConfiguredProvider, ModelOptions},
    extension::{Provider, ProviderSlot},
    foreign::{self, count, fields, flag, trimmed},
    provider::ReportStatus,
};
use vis_gateway_core::{
    Header,
    extensions::{ProviderBindings, ProviderCallback, provider_handler},
    services::Probe,
};
use vis_llm::{CredentialError, Credentials, Definition, Resolved};
use vis_llm_providers::{
    catalog::Catalog,
    limits,
    ports::{BoxFuture, Headers},
    presets::{ApiStyle, AuthKind},
};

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
            api_style: Option<Stated>,
        }
        let extra: Extra = self.extra.as_ref().map(foreign::view).unwrap_or_default();
        let Some(Stated(given)) = extra.api_style else {
            return Ok(None);
        };
        let name = given.trim();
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

/// A text that an answer must get right when it has it. JSON of another type is an empty text,
/// so the check of the text refuses the answer.
#[derive(Default)]
struct Stated(String);

impl<'de> Deserialize<'de> for Stated {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        foreign::text(from).map(|text| Self(text.into_owned()))
    }
}

/// The answer of a token callback. The token is secret, so it has no `Debug`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Token {
    #[serde(deserialize_with = "trimmed")]
    token: Option<String>,
    api_url: Option<Stated>,
    #[serde(deserialize_with = "trimmed")]
    api_style: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    responses_path: Option<String>,
    #[serde(deserialize_with = "fields")]
    llm_headers: Option<Map<String, Value>>,
}

/// The API that an extension names. Only a built-in provider uses Cloud Code.
fn style(word: &str) -> Option<ApiStyle> {
    ApiStyle::from_word(word).filter(|style| *style != ApiStyle::CloudCode)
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

fn headers<'a>(given: impl Iterator<Item = (&'a str, &'a str)>) -> Headers {
    let headers = given.filter_map(|(name, value)| {
        if !name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-')
            || Header::named(name).is_some_and(Header::is_transport)
            || value.bytes().any(|b| b.is_ascii_control())
        {
            return None;
        }
        Some((name, value.to_owned()))
    });
    headers.take(24).collect()
}

/// The headers of an answer. A value of another type is left out.
fn texts(given: &Map<String, Value>) -> Headers {
    let texts = given.iter();
    headers(texts.filter_map(|(name, value)| Some((name.as_str(), value.as_str()?))))
}

async fn inspect(
    lease: &Lease,
    id: &str,
    callback: ProviderCallback,
    probe: Probe,
) -> Option<Value> {
    provider_handler(lease.provider(id)?, callback.slot())?;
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

fn definition(declared: &Provider, enrich: Option<&Value>) -> Definition {
    let preset = declared.preset.clone().unwrap_or_default();
    let names = preset.default_models.iter().flatten();
    let names = names.map(|name| name.trim());
    let models = names
        .filter(|name| !name.is_empty())
        .map(|name| ConfiguredModel {
            name: name.into(),
            ..ConfiguredModel::default()
        });
    let mut entry = ConfiguredProvider {
        id: declared.id.trim().to_owned(),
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
    let mut def = Definition::from(&entry);
    def.project = true;
    let base_url = preset.base_url.as_deref().map(str::trim);
    def.base_url = base_url.and_then(endpoint).map(str::to_owned);
    def.style = preset.api_style.as_deref().map(str::trim).and_then(style);
    let path = preset.responses_path.as_deref().map(str::trim);
    let path = path.filter(|path| is_response_path(path));
    def.responses_path = path.map(str::to_owned);
    let given = preset.llm_headers.iter().flatten();
    def.extra_headers = headers(given.map(|(name, value)| (name.as_str(), value.as_str())));
    def.extra_body = preset.extra_body.unwrap_or_default();
    def.network = preset.network.map(Into::into).unwrap_or_default();
    def
}

/// The lists of a session leave such a provider out until the configuration names it.
pub(in crate::host) fn is_hidden(declared: &Provider) -> bool {
    declared.preset.as_ref().and_then(|preset| preset.is_hidden) == Some(true)
}

async fn inspected_definition(lease: &Lease, id: &str, probe: Probe) -> Option<Definition> {
    let declared = lease.provider(id)?;
    let models = inspect(lease, id, ProviderCallback::EnrichModels, probe).await;
    Some(definition(declared, models.as_ref()))
}

pub(in crate::host) async fn fleet(
    lease: &Lease,
    probe: Probe,
) -> Vec<vis_llm::native::ProjectProviderRow> {
    let mut rows = Vec::new();
    let catalog = Catalog::default();
    for id in lease.ids() {
        let Some(declared) = lease.provider(id) else {
            continue;
        };
        let status = inspect(lease, id, ProviderCallback::Status, probe).await;
        let quota = inspect(lease, id, ProviderCallback::Limits, probe).await;
        let Some(def) = inspected_definition(lease, id, probe).await else {
            continue;
        };
        let mut provider = def.row(&catalog, &[]);
        let auth = provider_handler(declared, ProviderSlot::AuthFn).map(|_| AuthKind::OAuth);
        provider.label = declared.label.clone();
        provider.managed = declared.is_managed == Some(true);
        let status = vis_llm::native::bound_status(status.as_ref());
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .ok()
            .and_then(|d| d.as_millis().try_into().ok())
            .unwrap_or_default();
        rows.push(vis_llm::native::ProjectProviderRow {
            provider,
            is_hidden: is_hidden(declared),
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
        Some(Stated(url)) => Some(endpoint(url.trim())?.to_owned()),
        None => None,
    };
    Some(Resolved {
        credential: Some(token),
        token_base,
        style: answer.api_style.as_deref().and_then(style),
        responses_path: answer.responses_path.filter(|path| is_response_path(path)),
        headers: answer.llm_headers.as_ref().map(texts),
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
            let declared = lease.provider(id).ok_or(CredentialError::Unavailable)?;
            let bound = |slot| provider_handler(declared, slot).is_some();
            let read = async || {
                for slot in [ProviderSlot::GetTokenFn, ProviderSlot::DetectFn] {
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
            if rejected.is_some() && bound(ProviderSlot::RefreshTokenFn) {
                let arguments = vec![Value::from(rejected)];
                if let Ok(value) = lease
                    .invoke(id, ProviderSlot::RefreshTokenFn, arguments)
                    .await
                    && let Some(result) = credential(&value)
                {
                    return Ok(result);
                }
            }
            Err(CredentialError::Missing)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::{Provider, definition};
    use serde_json::json;

    #[test]
    fn the_timeouts_of_a_preset_reach_the_requests() {
        let declared: Provider = serde_json::from_value(json!({
            "id": "example", "label": "Example",
            "preset": {"default_models": ["slow"], "network": {"ttft_timeout_ms": 600_000}},
        }))
        .unwrap();
        let network = definition(&declared, None).network;
        assert_eq!(network.ttft_timeout_ms, Some(600_000));
        assert_eq!(network.idle_timeout_ms, None);
    }
}
