//! Convert approved declarations into scoped fleet rows and inference leases.
use super::*;
use crate::host::runtime::provider_scope::Lease;
use vis_gateway_core::{
    extensions::{ProviderBindings, ProviderCallback},
    services::Probe,
};
use vis_llm::{CredentialError, Credentials, Definition, Resolved};
use vis_llm_providers::{
    catalog::Catalog,
    limits,
    ports::{Headers, LocalFuture},
    presets::{ApiStyle, AuthKind},
};

fn text(value: &Value) -> Option<&str> {
    value.as_str().map(str::trim).filter(|s| !s.is_empty())
}

fn style(value: &Value) -> Option<ApiStyle> {
    match text(value)? {
        "openai" | "chat" | "openai-compatible-chat" => Some(ApiStyle::Chat),
        "anthropic" | "messages" => Some(ApiStyle::Messages),
        "openai-responses" | "responses" | "openai-compatible-responses" => {
            Some(ApiStyle::Responses)
        }
        "gemini" => Some(ApiStyle::Gemini),
        _ => None,
    }
}

fn endpoint(value: &Value) -> Option<&str> {
    let url = text(value)?;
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

fn response_path(value: &Value) -> Option<String> {
    text(value)
        .filter(|path| {
            path.starts_with('/')
                && !path.starts_with("//")
                && !path.contains(['#', '?', '\\', '\r', '\n'])
        })
        .map(str::to_owned)
}

fn headers(value: &Value) -> Option<Headers> {
    Some(
        value
            .as_object()?
            .iter()
            .filter_map(|(name, value)| {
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
            })
            .take(24)
            .collect(),
    )
}

async fn inspect(
    lease: &Lease,
    id: &str,
    callback: ProviderCallback,
    probe: Probe,
) -> Option<Value> {
    let row = lease.provider(id)?;
    row["callbacks"].get(callback.slot())?;
    let cached = lease.cached(id, callback);
    // A cached answer has no age, so a recent check is not known here.
    let is_live = matches!(probe, Probe::Recent | Probe::All);
    if probe != Probe::None && (cached.is_none() || is_live) {
        lease.call(id, callback).await.ok().or(cached)
    } else {
        cached
    }
}

fn definition(row: &Value, enrich: Option<&Value>) -> Option<Definition> {
    let id = text(&row["id"])?;
    let preset = &row["preset"];
    let mut entry = ConfiguredProvider {
        id: id.into(),
        ..ConfiguredProvider::default()
    };
    entry.models = preset["default_models"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(text)
        .take(256)
        .map(|name| ConfiguredModel {
            name: name.into(),
            ..Default::default()
        })
        .collect();
    if let Some(enriched) = enrich.and_then(Value::as_array).filter(|rows| {
        rows.iter().all(|row| {
            row["extra"]["api_style"].is_null() || style(&row["extra"]["api_style"]).is_some()
        })
    }) {
        for model in enriched.iter().take(256) {
            let Some(name) = text(&model["name"]) else {
                continue;
            };
            let mut options = model["extra"].as_object().cloned().unwrap_or_default();
            for field in ["is_tools_supported", "is_vision_supported"] {
                if model[field].is_boolean() {
                    options.insert(field.into(), model[field].clone());
                }
            }
            let model = ConfiguredModel {
                name: name.into(),
                context: model["context"].as_u64(),
                api_style: options.get("api_style").and_then(text).map(str::to_owned),
                options: options.into_iter().collect(),
                ..Default::default()
            };
            if let Some(prior) = entry.models.iter_mut().find(|prior| prior.name == name) {
                *prior = model;
            } else {
                entry.models.push(model);
            }
        }
    }
    let mut def = entry.definition();
    def.project = true;
    def.base_url = endpoint(&preset["base_url"]).map(str::to_owned);
    def.style = style(&preset["api_style"]);
    def.responses_path = response_path(&preset["responses_path"]);
    def.extra_headers = headers(&preset["llm_headers"]).unwrap_or_default();
    def.extra_body = preset["extra_body"]
        .as_object()
        .cloned()
        .unwrap_or_default();
    Some(def)
}

async fn inspected_definition(lease: &Lease, id: &str, probe: Probe) -> Option<Definition> {
    let declaration = lease.provider(id)?;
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
        let Some(declaration) = lease.provider(id) else {
            continue;
        };
        let status = inspect(lease, id, ProviderCallback::Status, probe).await;
        let quota = inspect(lease, id, ProviderCallback::Limits, probe).await;
        let Some(def) = inspected_definition(lease, id, probe).await else {
            continue;
        };
        let mut provider = def.row(&catalog, &[]);
        provider.label = declaration["label"].as_str().unwrap_or(id).into();
        provider.managed = declaration["is_managed"] == true;
        let status = vis_llm::native::bound_status(status.as_ref());
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .ok()
            .and_then(|d| d.as_millis().try_into().ok())
            .unwrap_or_default();
        rows.push(vis_llm::native::ProjectProviderRow {
            provider,
            auth: if declaration["callbacks"].get("auth_fn").is_some() {
                Some(AuthKind::OAuth)
            } else {
                None
            },
            status,
            limits: if quota.is_some() {
                vis_llm::native::bound_limits(id, quota.as_ref(), now)
            } else {
                limits::empty_report(id, "unsupported", 0)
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
    let token = text(&value["token"])?;
    if token.bytes().any(|b| b.is_ascii_control()) {
        return None;
    }
    let token_base = endpoint(&value["api_url"]).map(str::to_owned);
    if !value["api_url"].is_null() && token_base.is_none() {
        return None;
    }
    Some(Resolved {
        credential: Some(token.into()),
        token_base,
        style: style(&value["api_style"]),
        responses_path: response_path(&value["responses_path"]),
        headers: headers(&value["llm_headers"]),
        ..Resolved::default()
    })
}

impl Credentials for ScopedCredentials {
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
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
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async move {
            let lease = self.lease().await?;
            let row = lease.provider(id).ok_or(CredentialError::Unavailable)?;
            let bound = |slot: &str| row["callbacks"].get(slot).is_some();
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
