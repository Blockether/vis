use super::*;
use std::time::Duration;
use tokio::{net::TcpListener, task::JoinHandle};
use vis_llm_providers::{
    alibaba_console::{
        Site,
        oauth::{self, Grant},
    },
    auth::{self, DeviceCode, DevicePoll, OAuth, OAuthToken, Pkce},
    ports::EntropyPort,
};

#[derive(Clone)]
enum Kind {
    ApiKey,
    Pkce(OAuth, Pkce),
    Device(OAuth, DeviceCode),
    /// The Alibaba Cloud sign-in that reads the plan quota from the console.
    Console(Site, Pkce),
    /// A sign-in that waits for the person: is it the same account as
    /// `same`, which has its workspace or organization id, or a new one?
    Confirm {
        oauth: OAuth,
        token: OAuthToken,
        same: String,
        label: String,
    },
    Done,
    Error,
}
pub(super) struct Flow {
    owner: String,
    /// The fallback account that signs in; `None` is the primary.
    account: Option<String>,
    end: i64,
    kind: Kind,
    job: Option<Job>,
}

struct Job(JoinHandle<()>);

/// A started sign-in: its kind, lifetime and poll wait in ms, and its loopback listener.
struct Started {
    kind: Kind,
    lifetime: u64,
    wait: u64,
    listener: Option<TcpListener>,
}
impl Drop for Job {
    fn drop(&mut self) {
        self.0.abort();
    }
}

fn flow_error() -> ApiError {
    ApiError::new(
        404,
        "unknown-flow",
        "Unknown or completed authorization flow.",
    )
}
/// The AccessKey pair that a provider entry may hold to read an Alibaba plan quota.
const ACCESS_KEY: [&str; 2] = ["access_key_id", "access_key_secret"];

/// Add the api-key prompt to a flow. An Alibaba plan quota comes from
/// **Connect cloud**, not from this prompt.
fn api_key_prompt(result: &mut Value) {
    if let Some(map) = result.as_object_mut() {
        map.insert(
            "instructions".into(),
            json!(["Enter the API key for this provider."]),
        );
    }
}

/// Whether a start or logout body asks for the Alibaba Cloud console sign-in.
fn console_purpose(input: &Value) -> Result<bool, ApiError> {
    match input.get("purpose") {
        None | Some(Value::Null) => Ok(false),
        Some(purpose) if purpose == "console" => Ok(true),
        Some(_) => Err(sdk_error("invalid-input", "purpose must be \"console\".")),
    }
}

fn no_console() -> ApiError {
    sdk_error(
        "auth-unsupported",
        "This provider has no Alibaba Cloud console sign-in.",
    )
}

const AUTH_FAILURE: &str = "Could not authorize the provider. Try signing in again.";

fn failed() -> ApiError {
    upstream("auth-failed", AUTH_FAILURE)
}

impl Routes {
    pub(super) fn cancel_owner(&self, id: &str) {
        self.flows.lock().retain(|_, flow| flow.owner != id);
    }
    pub(super) fn cancel(&self, input: &Value) -> Value {
        if let Some(id) = text(&input["flow_id"]) {
            self.flows.lock().remove(id);
        }
        json!({"status":"cancelled"})
    }
    fn flow(&self, id: &str) -> Result<(String, Kind), ApiError> {
        self.flows
            .lock()
            .get(id)
            .filter(|f| f.end > self.time.wall_ms())
            .map(|f| (f.owner.clone(), f.kind.clone()))
            .ok_or_else(flow_error)
    }
    pub(super) async fn start(&self, id: &str, input: &Value) -> Result<Value, ApiError> {
        self.start_account(id, None, input).await
    }
    /// The account of a live flow; `None` is the primary.
    fn flow_account(&self, id: &str) -> Option<String> {
        self.flows.lock().get(id).and_then(|f| f.account.clone())
    }
    /// Finish, poll or cancel a flow through the path of one account. A flow
    /// of another provider or account is unknown there.
    pub(super) async fn account_flow(
        &self,
        op: ProviderOp,
        id: &str,
        account: Option<&str>,
        input: &Value,
    ) -> Result<Value, ApiError> {
        let mine = text(&input["flow_id"]).is_some_and(|flow| {
            self.flows
                .lock()
                .get(flow)
                .is_some_and(|f| f.owner == id && f.account.as_deref() == account)
        });
        match op {
            ProviderOp::AuthCancel if !mine => Ok(json!({"status":"cancelled"})),
            ProviderOp::AuthCancel => Ok(self.cancel(input)),
            _ if !mine => Err(flow_error()),
            ProviderOp::AuthPoll => self.poll(input),
            _ => self.complete_manual(input).await,
        }
    }
    /// Start a sign-in of one account of `id`; `None` is the primary.
    pub(super) async fn start_account(
        &self,
        id: &str,
        account: Option<&str>,
        input: &Value,
    ) -> Result<Value, ApiError> {
        let console = console_purpose(input)?;
        if account.is_some() && console {
            return Err(no_console());
        }
        let _guard = self.mutation.lock().await;
        self.flows
            .lock()
            .retain(|_, f| f.owner != id || f.account.as_deref() != account);
        self.flows.lock().retain(|_, f| f.end > self.time.wall_ms());
        if self.flows.lock().len() >= 128 {
            return Err(ApiError::new(
                409,
                "auth-busy",
                "There are too many active sign-in flows.",
            ));
        }
        if console {
            return self.start_console(id).await;
        }
        self.check_headless(id)?;
        let flow_id = random_tag().map_err(|_| failed())?;
        let mut result = json!({"flow_id":flow_id,"provider_id":id});
        let Started {
            kind,
            lifetime,
            wait,
            listener,
        } = self.start_kind(id, account, &mut result).await?;
        let end = self
            .time
            .wall_ms()
            .saturating_add(lifetime.try_into().unwrap_or(i64::MAX));
        result["expires_at"] = json!(end);
        // The task looks up its flow, so the flow must be there before the task runs.
        let mut flows = self.flows.lock();
        let job = self.flow_job(&flow_id, &kind, wait, listener);
        flows.insert(
            flow_id,
            Flow {
                owner: id.into(),
                account: account.map(str::to_owned),
                end,
                kind,
                job,
            },
        );
        Ok(result)
    }
    /// The task that polls a device sign-in or waits for its loopback callback.
    fn flow_job(
        &self,
        flow_id: &str,
        kind: &Kind,
        wait: u64,
        listener: Option<TcpListener>,
    ) -> Option<Job> {
        let weak = self.weak.clone();
        let job_id = flow_id.to_owned();
        match (kind, listener) {
            (Kind::Device(..), _) => Some(Job(tokio::spawn(device_loop(weak, job_id, wait)))),
            (Kind::Pkce(a, _), Some(listener)) => redirect_uri(*a).map(|redirect| {
                Job(tokio::spawn(callback_loop(
                    weak, job_id, redirect, listener,
                )))
            }),
            _ => None,
        }
    }
    /// Refuse a provider without a sign-in flow Vis can run headless.
    fn check_headless(&self, id: &str) -> Result<(), ApiError> {
        if self
            .current()
            .providers
            .iter()
            .any(|entry| entry.id == id && entry.api_key_command.is_some())
        {
            return Err(sdk_error(
                "auth-self-minted",
                "This provider mints its own credential with api_key_command.",
            ));
        }
        let definition = self.lookup(id);
        let p = preset(id);
        if definition.is_none() && p.is_none() {
            return Err(unknown(id));
        }
        if p.is_some_and(|p| p.auth == AuthKind::Local) {
            return Err(sdk_error(
                "auth-unsupported",
                "This provider has no headless auth flow.",
            ));
        }
        Ok(())
    }
    /// Start the sign-in kind of `id` and describe it in `result`.
    async fn start_kind(
        &self,
        id: &str,
        account: Option<&str>,
        result: &mut Value,
    ) -> Result<Started, ApiError> {
        let Some(a) = adapter(id) else {
            if account.is_some() && auth::key_book(id).is_none() {
                return Err(sdk_error(
                    "auth-unsupported",
                    "Only the primary account of this provider takes a key.",
                ));
            }
            result["kind"] = json!("api-key");
            api_key_prompt(result);
            return Ok(Started {
                kind: Kind::ApiKey,
                lifetime: 900_000,
                wait: 0,
                listener: None,
            });
        };
        let client = self.credentials.client(id).ok_or_else(|| {
            sdk_error(
                "auth-unsupported",
                "This provider has no OAuth client configuration.",
            )
        })?;
        if matches!(a, OAuth::Codex | OAuth::Copilot) {
            self.start_device(a, client.id, result).await
        } else {
            self.start_pkce(id, a, client.id, result).await
        }
    }
    /// Start a device-code sign-in.
    async fn start_device(
        &self,
        a: OAuth,
        client_id: &str,
        result: &mut Value,
    ) -> Result<Started, ApiError> {
        let request = auth::device_start(a, client_id, self.credentials.copilot_domain.as_deref())
            .map_err(|_| failed())?;
        let (code, body) = self.exchange(request, 15_000).await.map_err(|_| failed())?;
        let device = DeviceCode::parse(a, code, &body).map_err(|_| failed())?;
        result["kind"] = json!("device");
        result["url"] = json!(device.verification_uri);
        result["verification_uri"] = json!(device.verification_uri);
        result["user_code"] = json!(device.user_code);
        result["interval_ms"] = json!(device.interval_ms);
        Ok(Started {
            lifetime: device.expires_in_ms.clamp(1, 900_000),
            wait: device.interval_ms,
            kind: Kind::Device(a, device),
            listener: None,
        })
    }
    /// Start a browser sign-in with PKCE, on the app callback, a loopback port or a pasted URL.
    async fn start_pkce(
        &self,
        id: &str,
        a: OAuth,
        client_id: &str,
        result: &mut Value,
    ) -> Result<Started, ApiError> {
        let challenge = Pkce::new(self.time.as_ref() as &dyn EntropyPort).map_err(|_| failed())?;
        let app = self.app_callbacks.contains(id);
        let challenge = if app {
            challenge.with_app_callback()
        } else {
            challenge
        };
        result["kind"] = json!("pkce");
        result["url"] = json!(
            challenge
                .authorize(a, client_id, None)
                .map_err(|_| failed())?
        );
        result["redirect_uri"] = json!(challenge.redirect_uri(a).map_err(|_| failed())?);
        let listener = if !app && let Some(port) = callback_port(a) {
            (self.bind_callback)(port).await
        } else {
            None
        };
        result["callback_mode"] = json!(if app {
            "app"
        } else if listener.is_some() {
            "loopback"
        } else {
            "manual"
        });
        let instruction = if a == OAuth::Antigravity {
            "Sign in with Google in the browser, then return to Vis."
        } else {
            "Sign in to Anthropic in the browser, then return to Vis."
        };
        result["instructions"] = if app {
            json!([instruction])
        } else {
            json!([
                instruction,
                "If automatic return is unavailable, paste the final browser URL."
            ])
        };
        Ok(Started {
            kind: Kind::Pkce(a, challenge),
            lifetime: 900_000,
            wait: 0,
            listener,
        })
    }
    /// Start the Alibaba Cloud sign-in of the console site of `id`. It belongs to
    /// the primary account of that plan.
    async fn start_console(&self, id: &str) -> Result<Value, ApiError> {
        let account: Option<&str> = None;
        let site = self.console_site_of(id).ok_or_else(no_console)?;
        let entropy: &dyn EntropyPort = self.time.as_ref();
        let challenge = Pkce::new(entropy).map_err(|_| failed())?;
        let flow_id = random_tag().map_err(|_| failed())?;
        let listener = (self.bind_callback)(oauth::CALLBACK_PORT).await;
        let end = self.time.wall_ms().saturating_add(900_000);
        let result = json!({
            "flow_id": flow_id,
            "provider_id": id,
            "kind": "pkce",
            "purpose": "console",
            "url": oauth::authorize_url(site, &challenge),
            "redirect_uri": oauth::REDIRECT_URI,
            "callback_mode": if listener.is_some() { "loopback" } else { "manual" },
            "instructions": [
                "Sign in to Alibaba Cloud in the browser, then return to Vis.",
                "If automatic return is unavailable, paste the final browser URL."
            ],
            "expires_at": end,
        });
        // The task looks up its flow, so the flow must be there before the task runs.
        let mut flows = self.flows.lock();
        let job = listener.map(|listener| {
            Job(tokio::spawn(callback_loop(
                self.weak.clone(),
                flow_id.clone(),
                oauth::REDIRECT_URI,
                listener,
            )))
        });
        flows.insert(
            flow_id,
            Flow {
                owner: id.into(),
                account: account.map(str::to_owned),
                end,
                kind: Kind::Console(site, challenge),
                job,
            },
        );
        Ok(result)
    }
    /// Trade the code of a console sign-in for a session and save it.
    async fn finish_console(
        &self,
        flow: &str,
        site: Site,
        challenge: &Pkce,
        value: &str,
    ) -> Result<(), ApiError> {
        let (code, state, manual) = callback(oauth::REDIRECT_URI, value).ok_or_else(|| {
            sdk_error(
                "invalid-input",
                "The authorization redirect or code is invalid.",
            )
        })?;
        let request = oauth::code_request(site, challenge, &code, state.as_deref(), manual)
            .ok_or_else(|| {
                sdk_error(
                    "invalid-input",
                    "The authorization code does not match the sign-in flow.",
                )
            })?;
        let (status, body) = self.exchange(request, 15_000).await.map_err(|_| failed())?;
        let Grant::Session(session) =
            oauth::parse_session(status, &body, None, self.time.wall_ms())
        else {
            return Err(failed());
        };
        self.flow(flow)?;
        self.credentials
            .save_console(site, Some(&session))
            .await
            .map_err(|_| failed())?;
        self.forget_console();
        Ok(())
    }
    /// End the Alibaba Cloud sign-in of the console site of `id`. Alibaba is
    /// asked to revoke it; the local sign-in goes either way.
    async fn logout_console(&self, id: &str) -> Result<Value, ApiError> {
        let site = self.console_site_of(id).ok_or_else(no_console)?;
        let Some(session) = self.credentials.console_session(site) else {
            return Ok(json!({"status":"not-authenticated"}));
        };
        // Best effort: an unreachable Alibaba must not keep the sign-in here.
        let _ = self
            .exchange(oauth::revoke_request(site, &session.refresh_token), 5_000)
            .await;
        self.credentials
            .save_console(site, None)
            .await
            .map_err(|_| {
                upstream(
                    "logout-failed",
                    "Could not remove the Alibaba Cloud sign-in.",
                )
            })?;
        self.forget_console();
        Ok(json!({"status":"logged-out"}))
    }
    async fn save_key(&self, id: &str, key: Option<String>) -> Result<bool, ApiError> {
        let mut config = self.current();
        let saved = config
            .providers
            .iter()
            .any(|p| p.id == id && p.api_key.is_some());
        if key.is_some() || saved {
            self.hooks
                .change(ConfigChange::Key(id.into(), key.clone()))
                .await?;
            if let Some(entry) = config.providers.iter_mut().find(|p| p.id == id) {
                entry.api_key = key;
            } else {
                config.providers.push(ConfiguredProvider {
                    id: id.into(),
                    api_key: key,
                    ..ConfiguredProvider::default()
                });
            }
            self.configure(config);
            self.flush(id);
        }
        Ok(saved)
    }
    /// Save or clear the AccessKey pair of `id`. Clearing a missing pair writes nothing.
    async fn save_access_key(&self, id: &str, pair: Option<[String; 2]>) -> Result<(), ApiError> {
        let mut config = self.current();
        let saved = config.providers.iter().any(|p| {
            p.id == id
                && ACCESS_KEY
                    .iter()
                    .any(|field| p.options.contains_key(*field))
        });
        if pair.is_none() && !saved {
            return Ok(());
        }
        let values = pair.map_or([None, None], |pair| pair.map(Some));
        for (field, value) in ACCESS_KEY.into_iter().zip(values.clone()) {
            self.hooks
                .change(ConfigChange::Secret(id.into(), field, value))
                .await?;
        }
        if !config.providers.iter().any(|p| p.id == id) {
            config.providers.push(ConfiguredProvider {
                id: id.into(),
                ..ConfiguredProvider::default()
            });
        }
        if let Some(entry) = config.providers.iter_mut().find(|p| p.id == id) {
            for (field, value) in ACCESS_KEY.into_iter().zip(values) {
                match value {
                    Some(value) => entry.options.insert(field.into(), json!(value)),
                    None => entry.options.remove(field),
                };
            }
        }
        self.configure(config);
        self.flush(id);
        Ok(())
    }
    pub(super) async fn complete_manual(&self, input: &Value) -> Result<Value, ApiError> {
        let result = self.complete(input).await?;
        if let Some(id) = text(&input["flow_id"])
            && let Some(flow) = self.flows.lock().get_mut(id)
        {
            flow.job.take();
        }
        Ok(result)
    }
    async fn complete(&self, input: &Value) -> Result<Value, ApiError> {
        let _guard = self.mutation.lock().await;
        let id = text(&input["flow_id"]).ok_or_else(flow_error)?;
        let (owner, kind) = self.flow(id)?;
        if let Kind::Confirm {
            oauth, token, same, ..
        } = &kind
        {
            let account = match input["confirm"].as_str() {
                Some("same") => Some(same.clone()),
                Some("new") => self.flow_account(id),
                _ => {
                    return Err(sdk_error(
                        "invalid-input",
                        "Answer whether this is the same account: same or new.",
                    ));
                }
            };
            self.credentials
                .save_oauth(*oauth, account.as_deref(), token)
                .await
                .map_err(|_| failed())?;
            self.settle(id, &owner);
            return Ok(json!({"status":"ok"}));
        }
        let value = text(&input["input"])
            .ok_or_else(|| sdk_error("missing-input", "Enter the provider's sign-in response."))?;
        if value.len() > 8_192
            || (matches!(kind, Kind::ApiKey) && value.contains(char::is_whitespace))
        {
            return Err(sdk_error(
                "invalid-input",
                "The provider sign-in response is invalid.",
            ));
        }
        match &kind {
            Kind::ApiKey => match self.flow_account(id) {
                Some(account) => {
                    self.credentials
                        .save_key(&owner, &account, Some(value))
                        .await
                        .map_err(|_| failed())?;
                    self.flush_account(&owner, &account);
                }
                None => {
                    self.save_key(&owner, Some(value.into())).await?;
                }
            },
            Kind::Pkce(a, challenge) => {
                if !self.finish_pkce(id, &owner, *a, challenge, value).await? {
                    return self.poll(input);
                }
            }
            Kind::Console(site, challenge) => {
                self.finish_console(id, *site, challenge, value).await?;
            }
            Kind::Done => return Ok(json!({"status":"ok"})),
            Kind::Error => return Err(failed()),
            Kind::Confirm { .. } => return self.poll(input),
            Kind::Device(..) => {
                return Err(sdk_error(
                    "auth-unsupported",
                    "Poll this device flow instead.",
                ));
            }
        }
        self.settle(id, &owner);
        Ok(json!({"status":"ok"}))
    }
    /// Save a sign-in, or hold it when another account has its workspace or
    /// organization id. Returns whether it was saved.
    async fn save_or_ask(&self, flow: &str, a: OAuth, token: OAuthToken) -> Result<bool, ApiError> {
        let account = self.flow_account(flow);
        if let Some(same) = self.credentials.shared_match(a, account.as_deref(), &token) {
            if let Some(f) = self.flows.lock().get_mut(flow) {
                f.kind = Kind::Confirm {
                    oauth: a,
                    token,
                    same: same.id,
                    label: same.label,
                };
            }
            return Ok(false);
        }
        self.credentials
            .save_oauth(a, account.as_deref(), &token)
            .await
            .map(|_| true)
            .map_err(|_| failed())
    }
    /// Trade the code of a provider sign-in for a token and save it. Returns
    /// whether it was saved; otherwise the flow waits for the person.
    async fn finish_pkce(
        &self,
        flow: &str,
        owner: &str,
        a: OAuth,
        challenge: &Pkce,
        value: &str,
    ) -> Result<bool, ApiError> {
        let expected = challenge.redirect_uri(a).map_err(|_| failed())?;
        let (code, state, manual) = callback(expected, value).ok_or_else(|| {
            sdk_error(
                "invalid-input",
                "The authorization redirect or code is invalid.",
            )
        })?;
        let client = self.credentials.client(owner).ok_or_else(failed)?;
        let request = challenge
            .exchange(a, &client, &code, state.as_deref(), manual)
            .map_err(|_| {
                sdk_error(
                    "invalid-input",
                    "The authorization code does not match the sign-in flow.",
                )
            })?;
        let token = self.token(a, request).await?;
        self.flow(flow)?;
        self.save_or_ask(flow, a, token).await
    }
    /// Save the token of flow `id`, then end the flow when the token is stored.
    async fn save_and_settle(
        &self,
        id: &str,
        owner: &str,
        a: OAuth,
        token: OAuthToken,
    ) -> Result<(), ApiError> {
        if self.save_or_ask(id, a, token).await? {
            self.settle(id, owner);
        }
        Ok(())
    }
    fn settle(&self, id: &str, owner: &str) {
        if let Some(flow) = self.flows.lock().get_mut(id) {
            flow.kind = Kind::Done;
        }
        self.driver.configure(self.credentials.fleet());
        self.flush(owner);
    }
    async fn token(&self, a: OAuth, req: HttpRequest) -> Result<OAuthToken, ApiError> {
        let (status, value) = self.exchange(req, 15_000).await.map_err(|_| failed())?;
        let email = if a == OAuth::Antigravity
            && (200..300).contains(&status)
            && let Some(access) = value["access_token"].as_str()
        {
            let response = self
                .exchange(auth::antigravity_userinfo(access), 4000)
                .await
                .ok();
            response
                .and_then(|(code, body)| auth::antigravity_email(code, &body).map(str::to_owned))
        } else {
            None
        };
        OAuthToken::parse(
            a,
            status,
            &value,
            None,
            email.as_deref(),
            self.time.wall_ms(),
        )
        .map_err(|_| failed())
    }
    pub(super) fn poll(&self, input: &Value) -> Result<Value, ApiError> {
        let id = text(&input["flow_id"]).ok_or_else(flow_error)?;
        let (_, kind) = self.flow(id)?;
        Ok(match kind {
            Kind::Done => json!({"status":"ok"}),
            Kind::Error => json!({"status":"error","message":AUTH_FAILURE}),
            Kind::Confirm { same, label, .. } => {
                json!({"status":"confirm-account","account":same,"label":label})
            }
            _ => json!({"status":"pending"}),
        })
    }
    async fn poll_device(&self, id: &str) -> Result<Option<u64>, ApiError> {
        let _guard = self.mutation.lock().await;
        let (owner, kind) = self.flow(id)?;
        let Kind::Device(a, device) = kind else {
            return Ok(None);
        };
        let client = self.credentials.client(&owner).ok_or_else(failed)?;
        let request = device
            .poll(a, client.id, self.credentials.copilot_domain.as_deref())
            .map_err(|_| failed())?;
        let (code, value) = self.exchange(request, 5_000).await.map_err(|_| failed())?;
        let extra = if a == OAuth::Copilot {
            match auth::copilot_poll(code, &value, Default::default(), self.time.wall_ms())
                .map_err(|_| failed())?
            {
                DevicePoll::Authorized(token) => {
                    self.flow(id)?;
                    let account = self.flow_account(id);
                    self.credentials
                        .save_copilot(account.as_deref(), &token)
                        .await
                        .map_err(|_| failed())?;
                    self.settle(id, &owner);
                    return Ok(None);
                }
                DevicePoll::Pending { extra_wait_ms } => extra_wait_ms,
            }
        } else {
            match auth::codex_poll(code, &value).map_err(|_| failed())? {
                DevicePoll::Authorized(grant) => {
                    self.flow(id)?;
                    let token = self
                        .token(a, grant.exchange(&client).map_err(|_| failed())?)
                        .await?;
                    self.flow(id)?;
                    self.save_and_settle(id, &owner, a, token).await?;
                    return Ok(None);
                }
                DevicePoll::Pending { extra_wait_ms } => extra_wait_ms,
            }
        };
        Ok(Some(device.interval_ms.saturating_add(extra)))
    }
    /// Sign out of one fallback account. Its row and id stay.
    pub(super) async fn logout_account(
        &self,
        id: &str,
        account: &str,
        input: &Value,
    ) -> Result<Value, ApiError> {
        if console_purpose(input)? {
            return Err(no_console());
        }
        let _guard = self.mutation.lock().await;
        self.flows
            .lock()
            .retain(|_, f| f.owner != id || f.account.as_deref() != Some(account));
        let cleared = if adapter(id).is_some() {
            self.credentials.logout(id, Some(account)).await
        } else {
            self.credentials.save_key(id, account, None).await
        }
        .map_err(|_| upstream("logout-failed", "Could not remove the provider sign-in."))?;
        self.flush_account(id, account);
        Ok(json!({"status":if cleared {"logged-out"} else {"not-authenticated"}}))
    }
    pub(super) async fn logout(&self, id: &str, input: &Value) -> Result<Value, ApiError> {
        let console = console_purpose(input)?;
        let _guard = self.mutation.lock().await;
        self.cancel_owner(id);
        if console {
            return self.logout_console(id).await;
        }
        let cleared = if adapter(id).is_some() {
            self.credentials
                .logout(id, None)
                .await
                .map_err(|_| upstream("logout-failed", "Could not remove the provider sign-in."))?;
            true
        } else {
            let cleared = self.save_key(id, None).await?;
            self.save_access_key(id, None).await?;
            cleared
        };
        self.configure(self.current());
        self.flush(id);
        Ok(json!({"status":if cleared {"logged-out"} else {"not-authenticated"}}))
    }
}

async fn device_loop(routes: Weak<Routes>, id: String, mut wait: u64) {
    loop {
        tokio::time::sleep(Duration::from_millis(wait)).await;
        let Some(routes) = routes.upgrade() else {
            break;
        };
        match routes.poll_device(&id).await {
            Ok(Some(delay)) => wait = delay,
            Ok(None) => break,
            Err(_) => {
                if let Some(flow) = routes.flows.lock().get_mut(&id) {
                    flow.kind = Kind::Error;
                }
                break;
            }
        }
    }
}

fn callback_port(a: OAuth) -> Option<u16> {
    match a {
        OAuth::Anthropic => Some(53692),
        OAuth::Antigravity => Some(51121),
        OAuth::Codex => Some(1455),
        OAuth::Copilot => None,
    }
}

async fn callback_loop(
    routes: Weak<Routes>,
    id: String,
    redirect: &'static str,
    listener: TcpListener,
) {
    use crate::native::oauth_loopback::Outcome;
    crate::native::oauth_loopback::listen(listener, redirect, Duration::from_secs(900), &|input| {
        let routes = routes.clone();
        let id = id.clone();
        Box::pin(async move {
            let routes = routes.upgrade()?;
            if routes
                .complete(&json!({"flow_id":id,"input":input}))
                .await
                .is_ok()
            {
                Some(Outcome::Complete)
            } else {
                routes.flow(&id).ok().map(|_| Outcome::Retry)
            }
        })
    })
    .await;
}

fn redirect_uri(a: OAuth) -> Option<&'static str> {
    match a {
        OAuth::Anthropic => Some("http://localhost:53692/callback"),
        OAuth::Codex => Some("http://localhost:1455/auth/callback"),
        OAuth::Antigravity => Some("http://localhost:51121/oauth-callback"),
        OAuth::Copilot => None,
    }
}

fn callback(redirect: &str, input: &str) -> Option<(String, Option<String>, bool)> {
    if let Some((base, query)) = input.split_once('?') {
        if base != redirect {
            return None;
        }
        let mut code = None;
        let mut state = None;
        for (key, value) in query.split('&').filter_map(|s| s.split_once('=')) {
            match key {
                "code" => code = decode(value),
                "state" => state = decode(value),
                _ => {}
            }
        }
        Some((code?, state, false))
    } else if redirect == auth::APP_CALLBACK_URI {
        None
    } else if let Some((code, state)) = input.split_once('#') {
        if input.contains("://") {
            return None;
        }
        Some((decode(code)?, Some(decode(state)?), true))
    } else if input.contains("://") {
        None
    } else {
        Some((input.into(), None, true))
    }
}

fn decode(value: &str) -> Option<String> {
    let mut bytes = value.bytes();
    let mut out = Vec::new();
    while let Some(c) = bytes.next() {
        match c {
            b'%' => out.push(
                (bytes.next()? as char).to_digit(16)? as u8 * 16
                    + (bytes.next()? as char).to_digit(16)? as u8,
            ),
            b'+' => out.push(b' '),
            c => out.push(c),
        }
    }
    let value = String::from_utf8(out).ok()?;
    (!value.trim().is_empty()).then_some(value)
}
