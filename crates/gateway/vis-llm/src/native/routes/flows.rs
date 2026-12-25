use super::*;
use input::{Confirm, Purpose, Step};
use std::time::Duration;
use tokio::{net::TcpListener, task::JoinHandle};
use vis_contract::provider::{
    CallbackMode, SignInAnswer, SignInFlow, SignInKind, SignInPurpose, SignInStatus,
};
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

/// A started sign-in: its kind, poll wait in ms and loopback listener, and what the client gets.
struct Started {
    kind: Kind,
    wait: u64,
    listener: Option<TcpListener>,
    flow: SignInFlow,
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

/// The answer of a step that has only a status.
fn answer(status: SignInStatus) -> Value {
    json!(SignInAnswer::new(status))
}

fn signed_out(was_signed_in: bool) -> Value {
    answer(if was_signed_in {
        SignInStatus::LoggedOut
    } else {
        SignInStatus::NotAuthenticated
    })
}

fn lines(lines: &[&str]) -> Nullable<Vec<String>> {
    Nullable::Value(lines.iter().map(|&line| line.into()).collect())
}

fn no_console() -> ApiError {
    sdk_error(
        "auth-unsupported",
        "This provider has no Alibaba Cloud console sign-in.",
    )
}

const PASTE_URL: &str = "If automatic return is unavailable, paste the final browser URL.";
/// How long a sign-in can stay open.
const LIFETIME_MS: u64 = 900_000;
const AUTH_FAILURE: &str = "Could not authorize the provider. Try signing in again.";

fn failed() -> ApiError {
    upstream("auth-failed", AUTH_FAILURE)
}

impl Routes {
    pub(super) fn cancel_owner(&self, id: &str) {
        self.flows.lock().retain(|_, flow| flow.owner != id);
    }
    pub(super) fn cancel(&self, input: &Step) -> Value {
        if let Some(id) = &input.flow_id {
            self.flows.lock().remove(id);
        }
        answer(SignInStatus::Cancelled)
    }
    fn flow(&self, id: &str) -> Result<(String, Kind), ApiError> {
        self.flows
            .lock()
            .get(id)
            .filter(|f| f.end > self.time.wall_ms())
            .map(|f| (f.owner.clone(), f.kind.clone()))
            .ok_or_else(flow_error)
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
        input: &Step,
    ) -> Result<Value, ApiError> {
        let mine = input.flow_id.as_deref().is_some_and(|flow| {
            self.flows
                .lock()
                .get(flow)
                .is_some_and(|f| f.owner == id && f.account.as_deref() == account)
        });
        match op {
            ProviderOp::AuthCancel if !mine => Ok(answer(SignInStatus::Cancelled)),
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
        purpose: &Purpose,
    ) -> Result<Value, ApiError> {
        let console = purpose.is_console()?;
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
        let Started {
            kind,
            wait,
            listener,
            flow,
        } = self.start_kind(id, account, &flow_id).await?;
        // The task looks up its flow, so the flow must be there before the task runs.
        let mut flows = self.flows.lock();
        let job = self.flow_job(&flow_id, &kind, wait, listener);
        flows.insert(
            flow_id,
            Flow {
                owner: id.into(),
                account: account.map(str::to_owned),
                end: flow.expires_at,
                kind,
                job,
            },
        );
        Ok(json!(flow))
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
        let time = self.time.clone();
        let job_id = flow_id.to_owned();
        match (kind, listener) {
            (Kind::Device(..), _) => Some(Job(tokio::spawn(device_loop(weak, time, job_id, wait)))),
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
    /// The end of a flow that lives for `lifetime` ms.
    fn end(&self, lifetime: u64) -> i64 {
        let lifetime = lifetime.try_into().unwrap_or(i64::MAX);
        self.time.wall_ms().saturating_add(lifetime)
    }
    /// Start the sign-in kind of `id`.
    async fn start_kind(
        &self,
        id: &str,
        account: Option<&str>,
        flow_id: &str,
    ) -> Result<Started, ApiError> {
        let Some(a) = adapter(id) else {
            if account.is_some() && auth::key_book(id).is_none() {
                return Err(sdk_error(
                    "auth-unsupported",
                    "Only the primary account of this provider takes a key.",
                ));
            }
            let end = self.end(LIFETIME_MS);
            return Ok(Started {
                kind: Kind::ApiKey,
                wait: 0,
                listener: None,
                flow: SignInFlow {
                    // An Alibaba plan quota comes from **Connect cloud**, not from this key.
                    instructions: lines(&["Enter the API key for this provider."]),
                    ..SignInFlow::new(flow_id.into(), id.into(), SignInKind::ApiKey, end)
                },
            });
        };
        let client = self.credentials.client(id).ok_or_else(|| {
            sdk_error(
                "auth-unsupported",
                "This provider has no OAuth client configuration.",
            )
        })?;
        if matches!(a, OAuth::Codex | OAuth::Copilot) {
            self.start_device(id, a, client.id, flow_id).await
        } else {
            self.start_pkce(id, a, client.id, flow_id).await
        }
    }
    /// Start a device-code sign-in.
    async fn start_device(
        &self,
        id: &str,
        a: OAuth,
        client_id: &str,
        flow_id: &str,
    ) -> Result<Started, ApiError> {
        let request = auth::device_start(a, client_id, self.credentials.copilot_domain.as_deref())
            .map_err(|_| failed())?;
        let (code, body) = self.exchange(request, 15_000).await.map_err(|_| failed())?;
        let device = DeviceCode::parse(a, code, &body).map_err(|_| failed())?;
        let end = self.end(device.expires_in_ms.clamp(1, LIFETIME_MS));
        Ok(Started {
            wait: device.interval_ms,
            flow: SignInFlow {
                url: Some(device.verification_uri.clone()),
                verification_uri: Some(device.verification_uri.clone()),
                user_code: Some(device.user_code.clone()),
                interval_ms: Some(device.interval_ms),
                ..SignInFlow::new(flow_id.into(), id.into(), SignInKind::Device, end)
            },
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
        flow_id: &str,
    ) -> Result<Started, ApiError> {
        let challenge = Pkce::new(self.time.as_ref() as &dyn EntropyPort).map_err(|_| failed())?;
        let app = self.app_callbacks.contains(id);
        let challenge = if app {
            challenge.with_app_callback()
        } else {
            challenge
        };
        let url = challenge
            .authorize(a, client_id, None)
            .map_err(|_| failed())?;
        let redirect = challenge.redirect_uri(a).map_err(|_| failed())?;
        let listener = if !app && let Some(port) = callback_port(a) {
            (self.bind_callback)(port).await
        } else {
            None
        };
        let mode = if app {
            CallbackMode::App
        } else {
            callback_mode(listener.as_ref())
        };
        let instruction = if a == OAuth::Antigravity {
            "Sign in with Google in the browser, then return to Vis."
        } else {
            "Sign in to Anthropic in the browser, then return to Vis."
        };
        let instructions = if app {
            lines(&[instruction])
        } else {
            lines(&[instruction, PASTE_URL])
        };
        let end = self.end(LIFETIME_MS);
        Ok(Started {
            flow: SignInFlow {
                url: Some(url),
                redirect_uri: Some(redirect.into()),
                callback_mode: Some(mode),
                instructions,
                ..SignInFlow::new(flow_id.into(), id.into(), SignInKind::Pkce, end)
            },
            kind: Kind::Pkce(a, challenge),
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
        let end = self.end(LIFETIME_MS);
        let instruction = "Sign in to Alibaba Cloud in the browser, then return to Vis.";
        let flow = SignInFlow {
            purpose: Some(SignInPurpose::Console),
            url: Some(oauth::authorize_url(site, &challenge)),
            redirect_uri: Some(oauth::REDIRECT_URI.into()),
            callback_mode: Some(callback_mode(listener.as_ref())),
            instructions: lines(&[instruction, PASTE_URL]),
            ..SignInFlow::new(flow_id.clone(), id.into(), SignInKind::Pkce, end)
        };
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
        Ok(json!(flow))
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
            return Ok(signed_out(false));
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
        Ok(signed_out(true))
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
            let halves = [&p.options.access_key_id, &p.options.access_key_secret];
            p.id == id && halves.into_iter().any(Option::is_some)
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
            [entry.options.access_key_id, entry.options.access_key_secret] = values;
        }
        self.configure(config);
        self.flush(id);
        Ok(())
    }
    pub(super) async fn complete_manual(&self, input: &Step) -> Result<Value, ApiError> {
        let result = self.complete(input).await?;
        if let Some(id) = &input.flow_id
            && let Some(flow) = self.flows.lock().get_mut(id)
        {
            flow.job.take();
        }
        Ok(result)
    }
    async fn complete(&self, input: &Step) -> Result<Value, ApiError> {
        let _guard = self.mutation.lock().await;
        let id = input.flow_id.as_deref().ok_or_else(flow_error)?;
        let (owner, kind) = self.flow(id)?;
        if let Kind::Confirm {
            oauth, token, same, ..
        } = &kind
        {
            let account = match input.confirm {
                Some(Confirm::Same) => Some(same.clone()),
                Some(Confirm::New) => self.flow_account(id),
                None => {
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
            return Ok(answer(SignInStatus::Ok));
        }
        let value = input.input.as_deref();
        let value = value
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
            Kind::Done => return Ok(answer(SignInStatus::Ok)),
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
        Ok(answer(SignInStatus::Ok))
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
        let (status, body) = self.exchange(req, 15_000).await.map_err(|_| failed())?;
        let mut token =
            OAuthToken::parse(a, status, &body, None, self.time.wall_ms()).map_err(|_| failed())?;
        if a == OAuth::Antigravity {
            let request = auth::antigravity_userinfo(&token.access_token);
            let answer = self.exchange(request, 4000).await.ok();
            token.account = answer.and_then(|(code, body)| auth::antigravity_email(code, &body));
        }
        Ok(token)
    }
    pub(super) fn poll(&self, input: &Step) -> Result<Value, ApiError> {
        let id = input.flow_id.as_deref().ok_or_else(flow_error)?;
        let (_, kind) = self.flow(id)?;
        Ok(json!(match kind {
            Kind::Done => SignInAnswer::new(SignInStatus::Ok),
            Kind::Error => SignInAnswer {
                message: Nullable::Value(AUTH_FAILURE.into()),
                ..SignInAnswer::new(SignInStatus::Error)
            },
            Kind::Confirm { same, label, .. } => SignInAnswer {
                account: Some(same),
                label: Some(label),
                ..SignInAnswer::new(SignInStatus::ConfirmAccount)
            },
            Kind::ApiKey | Kind::Pkce(..) | Kind::Device(..) | Kind::Console(..) => {
                SignInAnswer::new(SignInStatus::Pending)
            }
        }))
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
        let (code, body) = self.exchange(request, 5_000).await.map_err(|_| failed())?;
        let extra = if a == OAuth::Copilot {
            match auth::copilot_poll(code, &body, Default::default(), self.time.wall_ms())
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
            match auth::codex_poll(code, &body).map_err(|_| failed())? {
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
        purpose: &Purpose,
    ) -> Result<Value, ApiError> {
        if purpose.is_console()? {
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
        Ok(signed_out(cleared))
    }
    pub(super) async fn logout(&self, id: &str, purpose: &Purpose) -> Result<Value, ApiError> {
        let console = purpose.is_console()?;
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
        Ok(signed_out(cleared))
    }
}

async fn device_loop(routes: Weak<Routes>, time: Arc<NativeTime>, id: String, mut wait: u64) {
    loop {
        time.poll_wait(wait).await;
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

/// How the browser returns to a sign-in that this gateway waits for.
const fn callback_mode(listener: Option<&TcpListener>) -> CallbackMode {
    match listener {
        Some(_) => CallbackMode::Loopback,
        None => CallbackMode::Manual,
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
            let step = Step {
                flow_id: Some(id.clone()),
                input: Some(input),
                confirm: None,
            };
            if routes.complete(&step).await.is_ok() {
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
