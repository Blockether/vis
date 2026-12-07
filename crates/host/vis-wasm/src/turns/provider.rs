use super::Broker;
use crate::{FetchHttp, SqliteStore, ports::BrowserClock, sqlite::statement};
use js_sys::Function;
use serde_json::{Value, json};
use std::rc::Rc;
use vis_core::{
    ApiError,
    ports::Clock,
    services::{ApiFuture, Probe, ProviderOp, ProviderRoutes, Routing},
    store::{ModelPin, SessionFacts},
};
use vis_model::{
    Configured, CredentialError, Credentials, Definition, ModelDriver, Resolved, TokenizerLoader,
};
use vis_providers::{
    canonical::{CanonicalRequest, Route},
    catalog::{self, Model},
    codec::{chat, cloud_code, gemini, messages, responses},
    limits::{self, empty_report},
    ports::{ClockPort, LocalFuture, TimerPort},
    presets::{self, ApiStyle, preset},
    router::{self, Pick, Provider},
};
use wasm_bindgen::{JsCast, JsError, JsValue};

#[derive(Clone)]
pub(super) struct Factories {
    store: SqliteStore,
    pub provider: ModelDriver,
    pub route: Route,
    pub broker: Option<Broker>,
    pub extensions: bool,
    pub metadata: bool,
    pub pricing: Value,
    pub input_limit: Option<i64>,
    pub profile: Option<String>,
}

struct BrowserCredential(Resolved);

impl Credentials for BrowserCredential {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async move {
            if rejected.is_some() {
                Err(CredentialError::Unavailable)
            } else {
                Ok(self.0.clone())
            }
        })
    }
}

impl ClockPort for BrowserClock {
    fn wall_ms(&self) -> i64 {
        Clock::wall_ms(self) as i64
    }
    fn monotonic_ms(&self) -> u64 {
        Clock::monotonic_ms(self)
    }
}

impl TimerPort for BrowserClock {
    fn sleep_ms(&self, duration: u64) -> LocalFuture<'_, ()> {
        Clock::sleep(self, duration)
    }
}

pub(crate) struct ProviderConfig {
    pub callback: Function,
    pub id: String,
    pub endpoint: String,
    pub model: String,
    pub style: String,
    pub credential: String,
    pub project: Option<String>,
    pub broker: Option<Broker>,
    pub extensions: bool,
    pub metadata: bool,
    pub pricing: Value,
    pub input_limit: Option<i64>,
    pub resume_scope: Option<String>,
    pub tokenizer: Option<TokenizerLoader>,
}

impl ProviderConfig {
    pub(super) fn build(self, relay: &str, store: SqliteStore) -> Result<Factories, JsError> {
        let Self {
            callback,
            id,
            endpoint,
            model,
            style,
            credential,
            project,
            broker,
            extensions,
            metadata,
            pricing,
            input_limit,
            resume_scope,
            tokenizer,
        } = self;
        let style = match style.as_str() {
            "chat" => ApiStyle::Chat,
            "responses" => ApiStyle::Responses,
            "messages" => ApiStyle::Messages,
            "gemini" => ApiStyle::Gemini,
            "cloud-code" => ApiStyle::CloudCode,
            "" => preset(&id).map_or(ApiStyle::Chat, |p| p.style),
            _ => return Err(JsError::new("Invalid provider API style.")),
        };
        let endpoint = if endpoint.is_empty() {
            preset(&id).map_or("", |p| p.base_url).to_owned()
        } else {
            endpoint
        };
        if id.is_empty() || model.is_empty() || endpoint.is_empty() {
            return Err(JsError::new(
                "The browser provider needs an ID, model and endpoint.",
            ));
        }
        let facts = Definition {
            id: id.clone(),
            base_url: Some(endpoint.clone()),
            ..Definition::default()
        }
        .facts(style, &Resolved::default());
        let request = CanonicalRequest {
            model: model.clone(),
            stream: true,
            ..CanonicalRequest::default()
        };
        let target = match style {
            ApiStyle::Chat => chat::build_request(&request, &facts),
            ApiStyle::Messages => messages::build_request(&request, &facts),
            ApiStyle::Responses => responses::build_request(&request, &facts),
            ApiStyle::Gemini => gemini::build_request(&request, &facts),
            ApiStyle::CloudCode => cloud_code::build_request(&request, &facts, "", ""),
        }
        .url;
        // The launcher grants this scope to one account and rotates it on identity changes.
        let profile = resume_scope
            .filter(|scope| !scope.is_empty() && scope.len() <= 128)
            .map(|scope| {
                let binding = json!([scope, id, target, model, relay, project]);
                vis_codec::etag::sha256_hex(binding.to_string().as_bytes())
            });
        let lease = callback
            .call2(&JsValue::UNDEFINED, &target.into(), &relay.into())
            .and_then(JsCast::dyn_into::<Function>)
            .map_err(|_| JsError::new("The browser provider transport is unavailable."))?;
        let config = Configured {
            providers: vec![Definition {
                id: id.clone(),
                base_url: Some(endpoint),
                style: Some(style),
                models: vec![Model::from_name(&model)],
                ..Definition::default()
            }],
            ..Configured::default()
        };
        let clock = Rc::new(BrowserClock);
        let resolved = Resolved {
            credential: (!credential.is_empty()).then_some(credential),
            cloud_project: project,
            ..Resolved::default()
        };
        Ok(Factories {
            store,
            provider: ModelDriver::builder(
                config,
                Rc::new(FetchHttp::new(lease)),
                clock.clone(),
                clock,
                Rc::new(BrowserCredential(resolved)),
            )
            .with_tokenizer(tokenizer)
            .build(),
            broker,
            extensions,
            metadata,
            pricing,
            input_limit,
            profile,
            route: Route {
                provider: id,
                model,
            },
        })
    }
}

impl Routing for Factories {
    fn snapshot(&self, _: Probe) -> ApiFuture<'_, Value> {
        Box::pin(async { self.directory(None, None, &Value::Null).await })
    }

    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            Ok(ModelPin {
                provider: self.route.provider.clone(),
                model: self.route.model.clone(),
            })
        })
    }

    fn validate_pin(&self, pin: ModelPin) -> ApiFuture<'_, ModelPin> {
        Box::pin(async move {
            if pin.provider != self.route.provider {
                let message = "Select a provider configured on this gateway.";
                Err(ApiError::new(400, "unknown-provider", message)
                    .public(message)
                    .extra("provider_id", pin.provider))
            } else if pin.model.is_empty() || pin.model == self.route.model {
                Ok(pin)
            } else {
                Err(model_unavailable())
            }
        })
    }
}

fn model_unavailable() -> ApiError {
    ApiError::new(
        400,
        "invalid-model",
        "This model is not configured in the browser.",
    )
}

fn auth_unavailable() -> ApiError {
    ApiError::new(
        503,
        "provider-unavailable",
        "The browser provider sign-in relay is not available.",
    )
}

const DIRECTORY: &str =
    "CREATE TABLE IF NOT EXISTS browser_provider(id TEXT PRIMARY KEY,base TEXT NOT NULL)";

fn invalid(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

// A preset entry is public configuration, not a credential or a transport lease.
fn base_url(base: &str) -> bool {
    if base.len() > 2048
        || base
            .bytes()
            .any(|b| b.is_ascii_whitespace() || b.is_ascii_control() || b"@?#\\".contains(&b))
    {
        return false;
    }
    if let Some(tail) = base.strip_prefix("https://") {
        return !tail.split('/').next().unwrap_or_default().is_empty();
    }
    let Some(tail) = base.strip_prefix("http://") else {
        return false;
    };
    let authority = tail.split('/').next().unwrap_or_default();
    ["localhost", "127.0.0.1", "[::1]"].into_iter().any(|host| {
        authority == host
            || authority
                .strip_prefix(host)
                .and_then(|part| part.strip_prefix(':'))
                .is_some_and(|port| port.parse::<u16>().is_ok())
    })
}

impl Factories {
    async fn directory(
        &self,
        op: Option<ProviderOp>,
        id: Option<&str>,
        input: &Value,
    ) -> Result<Value, ApiError> {
        let active = &self.route;
        let mut statements = vec![statement(DIRECTORY, json!([]))];
        match op {
            Some(ProviderOp::Add) => {
                let id = input["id"]
                    .as_str()
                    .ok_or_else(|| invalid("id must be a non-blank provider id"))?;
                let preset = preset(id).ok_or_else(|| {
                    ApiError::new(
                        404,
                        "unknown-provider",
                        format!("no such provider preset: {id}"),
                    )
                })?;
                if id == active.provider {
                    return Err(ApiError::new(
                        409,
                        "provider-exists",
                        format!("{id} is already configured"),
                    ));
                }
                let base = input["base_url"].as_str().unwrap_or(preset.base_url);
                if !base_url(base) {
                    return Err(invalid("Use an HTTPS or loopback provider endpoint."));
                }
                statements.push(statement(
                    "INSERT OR IGNORE INTO browser_provider VALUES(?1,?2) RETURNING id",
                    json!([id, base]),
                ));
            }
            Some(ProviderOp::Remove) => {
                let id = id.unwrap_or_default();
                if id == active.provider {
                    return Err(ApiError::new(
                        409,
                        "provider-in-use",
                        "Change the active browser profile before removing its provider.",
                    ));
                }
                statements.push(statement(
                    "DELETE FROM browser_provider WHERE id=?1",
                    json!([id]),
                ));
            }
            Some(ProviderOp::Select) => {
                let id = input["provider"].as_str();
                if input["role"] != "primary" && !(input["role"] == "fallback" && id.is_none())
                    || id.is_some_and(|id| id != active.provider || input["model"] != active.model)
                {
                    return Err(invalid("Select only the active browser profile and model."));
                }
            }
            _ => {}
        }
        statements.push(statement(
            "SELECT id,base FROM browser_provider ORDER BY rowid",
            json!([]),
        ));
        let rows = self.store.sidecar(&statements).await?;
        if op == Some(ProviderOp::Add) && rows[1].as_array().is_some_and(Vec::is_empty) {
            return Err(ApiError::new(
                409,
                "provider-exists",
                format!(
                    "{} is already configured",
                    input["id"].as_str().unwrap_or_default()
                ),
            ));
        }
        let items = rows
            .as_array()
            .and_then(|rows| rows.last())
            .and_then(Value::as_array)
            .ok_or(vis_core::store::StoreError::Failed)?;
        if op == Some(ProviderOp::Presets) {
            let configured = std::iter::once(active.provider.as_str())
                .chain(items.iter().filter_map(|row| row["id"].as_str()))
                .collect::<Vec<_>>();
            return Ok(presets::picker(&configured, &[]));
        }
        // A persisted directory is machine configuration. It does not grant a
        // model lease. The launch profile remains usable when this list changes.
        let use_profile = items.is_empty();
        if op == Some(ProviderOp::Select) {
            let selected = use_profile || input["role"] == "primary";
            return Ok(
                json!({"default_provider":selected.then_some(&active.provider),
                "default_model":selected.then_some(&active.model),"fallback_provider":null,"fallback_model":null}),
            );
        }
        let fleet: Vec<_> = if use_profile {
            self.provider.fleet()
        } else {
            items
                .iter()
                .filter_map(|row| {
                    let id = row["id"].as_str().filter(|id| *id != active.provider)?;
                    let preset = preset(id)?;
                    Some(Provider {
                        id: id.into(),
                        label: preset.label.into(),
                        base_url: row["base"].as_str().map(str::to_owned),
                        models: preset
                            .defaults
                            .iter()
                            .map(|name| Model::from_name(*name))
                            .collect(),
                        ..Provider::default()
                    })
                })
                .collect()
        };
        let pick = Pick {
            provider: active.provider.clone(),
            model: active.model.clone(),
        };
        let now = Clock::wall_ms(&BrowserClock) as i64;
        if op == Some(ProviderOp::Catalog) {
            let mut rows = Vec::new();
            for provider in fleet {
                let report = idle_report(&provider.id, now);
                let preset = preset(&provider.id)
                    .copied()
                    .unwrap_or_else(|| Definition::default().preset_or_custom());
                rows.extend(
                    provider
                        .models
                        .iter()
                        .filter(|m| m.chat_capable())
                        .map(|model| {
                            let mut row = model.wire(
                                preset,
                                false,
                                pick.provider == provider.id && pick.model == model.name,
                                &report,
                            );
                            row["provider"] = json!(provider.id);
                            row
                        }),
                );
            }
            let mut catalog = crate::provider_routes::unconfigured(ProviderOp::Catalog, "")?;
            catalog["models"] = json!(rows);
            return Ok(catalog);
        }
        let status = public_status();
        let mut result = json!({"providers":fleet.iter().map(|provider| {
            let limits = idle_report(&provider.id, now);
            router::fleet_row(provider, use_profile.then_some(&pick), None, &status, &limits)
        }).collect::<Vec<_>>()});
        if op == Some(ProviderOp::Remove) {
            result["is_removed"] = true.into();
        }
        Ok(result)
    }
}

fn public_status() -> Value {
    json!({"auth_state":"unverified","is_authenticated":false})
}

fn idle_report(id: &str, now: i64) -> Value {
    let (kind, note) = if preset(id).is_some() {
        ("unsupported", "Provider does not expose limit metadata.")
    } else {
        ("unknown-provider", "Provider is not registered.")
    };
    let mut report = empty_report(id, kind, now);
    report["dynamic"]["note"] = json!(note);
    report
}

fn metadata_unavailable() -> ApiError {
    ApiError::new(
        503,
        "provider-metadata-unavailable",
        "The browser provider metadata relay is not available.",
    )
}

impl Factories {
    async fn metadata(&self, op: &str) -> Result<Option<(u16, Value)>, ApiError> {
        let Some(broker) = self.broker.as_ref().filter(|_| self.metadata) else {
            return Ok(None);
        };
        let mut reply = broker
            .call(
                "provider-metadata",
                json!({"op":op,"provider_id":self.route.provider}),
                metadata_unavailable,
            )
            .await?;
        let status = reply["status"]
            .as_u64()
            .and_then(|n| u16::try_from(n).ok())
            .filter(|n| (100..600).contains(n))
            .ok_or_else(metadata_unavailable)?;
        let body = reply
            .get_mut("body")
            .ok_or_else(metadata_unavailable)?
            .take();
        Ok(Some((status, body)))
    }

    async fn models(&self, show_all: bool) -> Result<Value, ApiError> {
        let definition = Definition {
            id: self.route.provider.clone(),
            ..Definition::default()
        };
        let preset = definition.preset_or_custom();
        let mut models = vec![Model::from_name(&self.route.model)];
        if let Some((status, body)) = self.metadata("models").await? {
            let discovered = catalog::parse_models(preset.catalog, status, &body)
                .map_err(|_| metadata_unavailable())?;
            models = catalog::Catalog::default().hydrate(preset, &models, &discovered);
        }
        Ok(catalog::model_names(preset, &models, show_all))
    }

    async fn quota(&self) -> Result<Value, ApiError> {
        let id = &self.route.provider;
        let now = Clock::wall_ms(&BrowserClock) as i64;
        let report = match self.metadata("limits").await? {
            Some((status, body)) => {
                let label = preset(id).map_or(id.as_str(), |preset| preset.label);
                limits::present_report(
                    label,
                    limits::parse_usage(id, status, &body, Some(&self.route.model), None, now),
                )
            }
            None => idle_report(id, now),
        };
        Ok(json!({"report":report}))
    }
}

impl ProviderRoutes for Factories {
    fn provider(
        &self,
        op: ProviderOp,
        id: Option<String>,
        _context: Option<String>,
        mut input: Value,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            if matches!(
                op,
                ProviderOp::Add
                    | ProviderOp::Remove
                    | ProviderOp::Presets
                    | ProviderOp::Select
                    | ProviderOp::Catalog
            ) {
                return self.directory(Some(op), id.as_deref(), &input).await;
            }
            if id.as_deref() != Some(&*self.route.provider) {
                return crate::provider_routes::unconfigured(op, id.as_deref().unwrap_or_default());
            }
            match op {
                ProviderOp::Models => return self.models(input["show_all"] == true).await,
                ProviderOp::Limits => return self.quota().await,
                ProviderOp::Status => return Ok(json!({"status":public_status()})),
                _ => {}
            }
            let verb = match op {
                ProviderOp::AuthStart => "start",
                ProviderOp::AuthComplete => "complete",
                ProviderOp::AuthPoll => "poll",
                ProviderOp::AuthCancel => "cancel",
                ProviderOp::Logout => "logout",
                _ => return Err(auth_unavailable()),
            };
            // Sign-in uses a server-owned session. The response is a public flow or status only.
            let broker = self.broker.as_ref().ok_or_else(auth_unavailable)?;
            let mut answer = broker
                .call(
                    "provider-auth",
                    json!({"op":verb,"provider_id":self.route.provider,
                "flow_id":input["flow_id"].take(),"input":input["input"].take()}),
                    auth_unavailable,
                )
                .await?;
            let fields = answer.as_object_mut().ok_or_else(auth_unavailable)?;
            if op == ProviderOp::AuthStart {
                if fields.get("provider_id").and_then(Value::as_str) != Some(&*self.route.provider)
                    || !fields
                        .get("kind")
                        .and_then(Value::as_str)
                        .is_some_and(|kind| matches!(kind, "pkce" | "device"))
                    || !fields.get("flow_id").is_some_and(Value::is_string)
                    || !fields
                        .get("expires_at")
                        .is_some_and(|v| v.as_u64().is_some())
                {
                    return Err(auth_unavailable());
                }
                fields.retain(|key, _| {
                    [
                        "flow_id",
                        "provider_id",
                        "kind",
                        "expires_at",
                        "url",
                        "redirect_uri",
                        "callback_mode",
                        "user_code",
                        "verification_uri",
                        "interval_ms",
                        "instructions",
                    ]
                    .contains(&key.as_str())
                });
            } else {
                if !fields.get("status").is_some_and(Value::is_string) {
                    return Err(auth_unavailable());
                }
                fields
                    .retain(|key, _| ["status", "message", "instructions"].contains(&key.as_str()));
            }
            Ok(answer)
        })
    }

    fn session_pin(&self, id: String, pin: Option<ModelPin>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            if pin
                .as_ref()
                .is_some_and(|pin| pin.model != self.route.model)
            {
                return Err(model_unavailable());
            }
            let (provider, model) = pin.map_or((None, None), |pin| {
                (
                    (!pin.provider.is_empty()).then_some(pin.provider),
                    Some(pin.model),
                )
            });
            self.store
                .queries(&[crate::sqlite::statement(
                    "UPDATE session_soul SET llm_pref_provider=?2,llm_pref_model=?3 WHERE id=?1",
                    json!([id, provider, model]),
                )])
                .await?;
            Ok(())
        })
    }

    fn session_default(&self, _session: &SessionFacts) -> ApiFuture<'_, Option<ModelPin>> {
        Box::pin(async { self.default_model().await.map(Some) })
    }
}
