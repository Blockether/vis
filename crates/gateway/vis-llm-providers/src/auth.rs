//! Pure credential adapters. The host owns consent, callbacks, time, and private storage.
use crate::{
    codec::json_bytes,
    ports::{EntropyPort, Header, Headers, HttpRequest, Method, PortError},
};
use base64::{
    Engine as _,
    engine::general_purpose::{URL_SAFE, URL_SAFE_NO_PAD},
};
use core::fmt::{self, Write};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value};
use vis_codec::etag::Sha256;
use vis_contract::foreign::{count, filled, flag, object, read};

pub const REFRESH_MARGIN_MS: i64 = 300_000;
pub const CODEX_DEVICE_REDIRECT: &str = "https://auth.openai.com/deviceauth/callback";
const CODEX_DEVICE_ROOT: &str = "https://auth.openai.com/api/accounts/deviceauth";
const USERINFO: &str = "https://www.googleapis.com/oauth2/v1/userinfo?alt=json";

#[expect(
    clippy::expect_used,
    reason = "the values are JSON records with string keys, and a Vec write cannot fail"
)]
fn file_json(value: &impl Serialize) -> Vec<u8> {
    vis_codec::json::to_vec(value).expect("JSON credential file")
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OAuth {
    Anthropic,
    Codex,
    Copilot,
    Antigravity,
}

impl OAuth {
    const fn token_url(self) -> &'static str {
        match self {
            Self::Anthropic => "https://platform.claude.com/v1/oauth/token",
            Self::Codex => "https://auth.openai.com/oauth/token",
            Self::Antigravity => "https://oauth2.googleapis.com/token",
            Self::Copilot => "https://github.com/login/oauth/access_token",
        }
    }

    fn pkce(self) -> Result<(&'static str, &'static str, &'static str), AuthError> {
        Ok(match self {
            Self::Anthropic => (
                "https://claude.ai/oauth/authorize",
                "http://localhost:53692/callback",
                "org:create_api_key user:profile user:inference user:sessions:claude_code user:mcp_servers user:file_upload",
            ),
            Self::Codex => (
                "https://auth.openai.com/oauth/authorize",
                "http://localhost:1455/auth/callback",
                "openid profile email offline_access",
            ),
            Self::Antigravity => (
                "https://accounts.google.com/o/oauth2/v2/auth",
                "http://localhost:51121/oauth-callback",
                concat!(
                    "https://www.googleapis.com/auth/cloud-platform ",
                    "https://www.googleapis.com/auth/userinfo.email ",
                    "https://www.googleapis.com/auth/userinfo.profile ",
                    "https://www.googleapis.com/auth/cclog ",
                    "https://www.googleapis.com/auth/experimentsandconfigs"
                ),
            ),
            Self::Copilot => return Err(AuthError::WrongFlow),
        })
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AuthError {
    WrongFlow,
    MissingField,
    StateMismatch,
    InvalidHost,
    Http(u16),
    Denied,
    Expired,
    Reauthentication,
}

fn ok(status: u16) -> Result<(), AuthError> {
    if (200..300).contains(&status) {
        Ok(())
    } else {
        Err(AuthError::Http(status))
    }
}

fn required(field: Option<String>) -> Result<String, AuthError> {
    field.ok_or(AuthError::MissingField)
}

/// Whole seconds. Some services write them as a text.
pub(crate) fn seconds<'de, D: Deserializer<'de>>(from: D) -> Result<Option<i64>, D::Error> {
    let value = Value::deserialize(from)?;
    let whole = value.as_i64();
    Ok(whole.or_else(|| {
        let text = || value.as_str()?.trim().parse().ok();
        let seconds: Option<f64> = value.as_f64().or_else(text);
        seconds.filter(|n| n.is_finite()).map(|n| n as i64)
    }))
}

/// The answer of a token endpoint. A device poll without a token has an `error`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct TokenReply {
    #[serde(deserialize_with = "filled")]
    access_token: Option<String>,
    #[serde(deserialize_with = "filled")]
    refresh_token: Option<String>,
    #[serde(deserialize_with = "seconds")]
    expires_in: Option<i64>,
    #[serde(deserialize_with = "object")]
    account: Owner,
    #[serde(deserialize_with = "object")]
    organization: Owner,
    #[serde(deserialize_with = "filled")]
    error: Option<String>,
}

/// Who owns a token.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Owner {
    #[serde(deserialize_with = "filled")]
    uuid: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct UserInfo {
    #[serde(deserialize_with = "filled")]
    email: Option<String>,
}

/// Whether a refresh answer says that the sign-in is gone.
pub fn grant_is_gone(status: u16, body: &str) -> bool {
    let reply: TokenReply = read(body).unwrap_or_default();
    matches!(status, 400 | 401) && reply.error.as_deref() == Some("invalid_grant")
}

pub(crate) fn encoded(input: &str) -> String {
    let mut result = String::new();
    for &byte in input.as_bytes() {
        match byte {
            b' ' => result.push('+'),
            b'-' | b'_' | b'.' | b'*' => result.push(char::from(byte)),
            byte if byte.is_ascii_alphanumeric() => result.push(char::from(byte)),
            byte => {
                let _ = write!(result, "%{byte:02X}");
            }
        }
    }
    result
}

pub(crate) fn form(fields: &[(&str, &str)]) -> String {
    fields
        .iter()
        .map(|(k, v)| format!("{}={}", encoded(k), encoded(v)))
        .collect::<Vec<_>>()
        .join("&")
}

fn post(url: String, kind: &'static str, body: Vec<u8>) -> HttpRequest {
    HttpRequest {
        method: Method::Post,
        url,
        headers: Headers::from([
            (Header::ContentType, kind.into()),
            (Header::Accept, "application/json".into()),
        ]),
        body,
    }
}

pub(crate) fn post_form(url: String, fields: &[(&str, &str)]) -> HttpRequest {
    post(
        url,
        "application/x-www-form-urlencoded",
        form(fields).into_bytes(),
    )
}

fn post_json(url: String, body: &impl Serialize) -> HttpRequest {
    post(url, "application/json", json_bytes(body))
}

/// The question for tokens to Anthropic. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(tag = "grant_type", rename_all = "snake_case")]
enum Grant<'a> {
    AuthorizationCode {
        client_id: &'a str,
        code: &'a str,
        state: &'a str,
        redirect_uri: &'a str,
        code_verifier: &'a str,
    },
    RefreshToken {
        client_id: &'a str,
        refresh_token: &'a str,
    },
}

/// The start of the device flow of Codex.
#[derive(Serialize)]
struct DeviceStart<'a> {
    client_id: &'a str,
}

/// The question if the person entered the code.
#[derive(Serialize)]
struct DeviceAsk<'a> {
    device_auth_id: &'a str,
    user_code: &'a str,
}

fn bearer_get(url: String, token: &str) -> HttpRequest {
    HttpRequest {
        method: Method::Get,
        url,
        headers: Headers::from([
            (Header::Accept, "application/json".into()),
            (Header::Authorization, format!("Bearer {token}").into()),
        ]),
        body: Vec::new(),
    }
}

/// The only supported non-loopback authorization-code callback.
pub const APP_CALLBACK_URI: &str = "com.blockether.viscompanion://oauth/callback";

#[derive(Clone)]
pub struct Pkce {
    verifier: String,
    state: String,
    app_callback: bool,
}

impl fmt::Debug for Pkce {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Pkce").finish_non_exhaustive()
    }
}

impl Pkce {
    pub fn from_bytes(verifier: [u8; 32], state: [u8; 32]) -> Self {
        Self {
            verifier: URL_SAFE_NO_PAD.encode(verifier),
            state: URL_SAFE_NO_PAD.encode(state),
            app_callback: false,
        }
    }

    pub fn new(entropy: &dyn EntropyPort) -> Result<Self, PortError> {
        let mut verifier = [0; 32];
        let mut state = [0; 32];
        entropy.fill(&mut verifier)?;
        entropy.fill(&mut state)?;
        Ok(Self::from_bytes(verifier, state))
    }

    pub fn state(&self) -> &str {
        &self.state
    }

    pub(crate) fn verifier(&self) -> &str {
        &self.verifier
    }

    /// The S256 challenge of the verifier.
    pub(crate) fn challenge(&self) -> String {
        URL_SAFE_NO_PAD.encode(Sha256::digest(self.verifier.as_bytes()))
    }

    /// Whether a returned state fits this flow. A manual code may omit it.
    pub(crate) fn accepts_state(&self, returned: Option<&str>, manual: bool) -> bool {
        returned
            .filter(|s| !s.trim().is_empty())
            .map_or(manual && !self.app_callback, |state| state == self.state)
    }

    /// Only use this for a client registered with the Vis app callback URI.
    #[must_use]
    pub fn with_app_callback(mut self) -> Self {
        self.app_callback = true;
        self
    }

    pub fn redirect_uri(&self, adapter: OAuth) -> Result<&'static str, AuthError> {
        let (_, redirect, _) = adapter.pkce()?;
        Ok(if self.app_callback {
            APP_CALLBACK_URI
        } else {
            redirect
        })
    }

    pub fn authorize(
        &self,
        adapter: OAuth,
        client_id: &str,
        codex_originator: Option<&str>,
    ) -> Result<String, AuthError> {
        let (endpoint, _, scope) = adapter.pkce()?;
        let redirect = self.redirect_uri(adapter)?;
        let challenge = URL_SAFE_NO_PAD.encode(Sha256::digest(self.verifier.as_bytes()));
        let mut fields = vec![
            ("client_id", client_id),
            ("response_type", "code"),
            ("redirect_uri", redirect),
            ("scope", scope),
            ("code_challenge", &challenge),
            ("code_challenge_method", "S256"),
            ("state", &self.state),
        ];
        match adapter {
            OAuth::Anthropic => fields.push(("code", "true")),
            OAuth::Codex => fields.extend([
                ("id_token_add_organizations", "true"),
                ("codex_cli_simplified_flow", "true"),
                ("originator", codex_originator.unwrap_or("vis")),
            ]),
            OAuth::Antigravity => {
                fields.extend([("access_type", "offline"), ("prompt", "consent")])
            }
            OAuth::Copilot => return Err(AuthError::WrongFlow),
        }
        Ok(format!("{endpoint}?{}", form(&fields)))
    }

    /// For an automatic callback, require the returned state. A manual code may omit state.
    pub fn exchange(
        &self,
        adapter: OAuth,
        client: &ClientCredentials<'_>,
        code: &str,
        returned_state: Option<&str>,
        manual: bool,
    ) -> Result<HttpRequest, AuthError> {
        let returned_state = returned_state.filter(|s| !s.trim().is_empty());
        if returned_state.map_or(!manual || self.app_callback, |s| s != self.state) {
            return Err(AuthError::StateMismatch);
        }
        let redirect = self.redirect_uri(adapter)?;
        exchange(adapter, client, code, &self.verifier, redirect, &self.state)
    }
}

#[derive(Clone, Copy)]
pub struct ClientCredentials<'a> {
    pub id: &'a str,
    pub secret: Option<&'a str>,
}

impl fmt::Debug for ClientCredentials<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("ClientCredentials").finish_non_exhaustive()
    }
}

fn exchange(
    adapter: OAuth,
    client: &ClientCredentials<'_>,
    code: &str,
    verifier: &str,
    redirect: &str,
    state: &str,
) -> Result<HttpRequest, AuthError> {
    if code.trim().is_empty() || verifier.trim().is_empty() {
        return Err(AuthError::MissingField);
    }
    let url = adapter.token_url().into();
    if adapter == OAuth::Anthropic {
        return Ok(post_json(
            url,
            &Grant::AuthorizationCode {
                client_id: client.id,
                code,
                state,
                redirect_uri: redirect,
                code_verifier: verifier,
            },
        ));
    }
    let mut fields = vec![
        ("grant_type", "authorization_code"),
        ("client_id", client.id),
        ("code", code),
        ("code_verifier", verifier),
        ("redirect_uri", redirect),
    ];
    if adapter == OAuth::Antigravity {
        fields.push((
            "client_secret",
            client.secret.ok_or(AuthError::MissingField)?,
        ));
    }
    Ok(post_form(url, &fields))
}

pub fn refresh_request(
    adapter: OAuth,
    client: &ClientCredentials<'_>,
    refresh: &str,
) -> Result<HttpRequest, AuthError> {
    let url = adapter.token_url().into();
    let mut fields = vec![
        ("grant_type", "refresh_token"),
        ("client_id", client.id),
        ("refresh_token", refresh),
    ];
    match adapter {
        OAuth::Anthropic => Ok(post_json(
            url,
            &Grant::RefreshToken {
                client_id: client.id,
                refresh_token: refresh,
            },
        )),
        OAuth::Codex => Ok(post_form(url, &fields)),
        OAuth::Antigravity => {
            fields.push((
                "client_secret",
                client.secret.ok_or(AuthError::MissingField)?,
            ));
            Ok(post_form(url, &fields))
        }
        OAuth::Copilot => Err(AuthError::WrongFlow),
    }
}

pub fn antigravity_userinfo(access_token: &str) -> HttpRequest {
    bearer_get(USERINFO.into(), access_token)
}

pub fn antigravity_email(status: u16, body: &str) -> Option<String> {
    ok(status).ok()?;
    read::<UserInfo>(body).ok()?.email
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexClaims {
    #[serde(rename = "https://api.openai.com/auth", deserialize_with = "object")]
    auth: CodexOwner,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexOwner {
    #[serde(deserialize_with = "filled")]
    chatgpt_account_id: Option<String>,
}

/// JWT claim parsing is for routing metadata, not signature verification.
pub fn codex_account_id(token: &str) -> Option<String> {
    let payload = token.split('.').nth(1)?;
    let bytes = URL_SAFE_NO_PAD
        .decode(payload)
        .or_else(|_| URL_SAFE.decode(payload))
        .ok()?;
    let claims: CodexClaims = read(str::from_utf8(&bytes).ok()?).ok()?;
    claims.auth.chatgpt_account_id
}

#[derive(Clone)]
pub struct OAuthToken {
    pub access_token: String,
    pub refresh_token: String,
    pub expires_at_ms: i64,
    pub account: Option<String>,
}

impl fmt::Debug for OAuthToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("OAuthToken")
            .field("expires_at_ms", &self.expires_at_ms)
            .finish_non_exhaustive()
    }
}

impl OAuthToken {
    pub fn usable_at(&self, now: i64) -> bool {
        self.expires_at_ms > now.saturating_add(REFRESH_MARGIN_MS)
    }

    pub fn parse(
        adapter: OAuth,
        status: u16,
        body: &str,
        previous: Option<&Self>,
        now: i64,
    ) -> Result<Self, AuthError> {
        ok(status)?;
        let reply: TokenReply = read(body).unwrap_or_default();
        let access_token = required(reply.access_token)?;
        let kept = previous.filter(|_| adapter == OAuth::Antigravity);
        let refresh_token = reply
            .refresh_token
            .or_else(|| kept.map(|token| token.refresh_token.clone()));
        let refresh_token = required(refresh_token)?;
        let expires_in = reply.expires_in.ok_or(AuthError::MissingField)?;
        let mut expires_at_ms = now.saturating_add(expires_in.saturating_mul(1000));
        let account = match adapter {
            OAuth::Anthropic => {
                expires_at_ms = expires_at_ms.saturating_sub(REFRESH_MARGIN_MS);
                reply.account.uuid.or(reply.organization.uuid)
            }
            OAuth::Codex => Some(required(codex_account_id(&access_token))?),
            // `antigravity_email` finds it.
            OAuth::Antigravity => None,
            OAuth::Copilot => return Err(AuthError::WrongFlow),
        }
        .or_else(|| previous.and_then(|token| token.account.clone()));
        Ok(Self {
            access_token,
            refresh_token,
            expires_at_ms,
            account,
        })
    }

    pub fn read_file(adapter: OAuth, bytes: &[u8]) -> Result<Self, AuthError> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Saved {
            #[serde(deserialize_with = "flag")]
            reauth_required: Option<bool>,
            #[serde(deserialize_with = "filled")]
            access_token: Option<String>,
            #[serde(deserialize_with = "filled")]
            refresh_token: Option<String>,
            #[serde(deserialize_with = "seconds")]
            expires_at_ms: Option<i64>,
            #[serde(deserialize_with = "filled")]
            account_uuid: Option<String>,
            #[serde(deserialize_with = "filled")]
            account_id: Option<String>,
            #[serde(deserialize_with = "filled")]
            email: Option<String>,
        }
        let json = str::from_utf8(bytes).map_err(|_| AuthError::MissingField)?;
        let saved: Saved = read(json).map_err(|_| AuthError::MissingField)?;
        if saved.reauth_required == Some(true) {
            return Err(AuthError::Reauthentication);
        }
        let access_token = required(saved.access_token)?;
        let account = match adapter {
            OAuth::Anthropic => saved.account_uuid,
            OAuth::Codex => Some(required(saved.account_id)?),
            OAuth::Antigravity => saved.email,
            OAuth::Copilot => return Err(AuthError::WrongFlow),
        };
        Ok(Self {
            access_token,
            refresh_token: required(saved.refresh_token)?,
            expires_at_ms: saved.expires_at_ms.ok_or(AuthError::MissingField)?,
            account,
        })
    }

    /// The credential file after the provider ended the sign-in: `read_file` refuses it from now
    /// on. The other fields stay, also those that Vis does not know.
    pub fn ended_file(bytes: &[u8]) -> serde_json::Result<Vec<u8>> {
        #[derive(Default, Deserialize, Serialize)]
        #[serde(default)]
        struct Ended {
            #[serde(flatten)]
            saved: Map<String, Value>,
            #[serde(deserialize_with = "flag")]
            reauth_required: Option<bool>,
        }
        let ended = Ended {
            reauth_required: Some(true),
            ..serde_json::from_slice(bytes)?
        };
        serde_json::to_vec_pretty(&ended)
    }

    pub fn file_bytes(&self, adapter: OAuth, now: i64) -> Result<Vec<u8>, AuthError> {
        #[derive(Serialize)]
        struct Base<'a> {
            access_token: &'a str,
            refresh_token: &'a str,
            expires_at_ms: i64,
        }
        #[derive(Serialize)]
        struct Claude<'a> {
            #[serde(flatten)]
            base: Base<'a>,
            account_uuid: Option<&'a str>,
            saved_at_ms: i64,
        }
        #[derive(Serialize)]
        struct Codex<'a> {
            #[serde(flatten)]
            base: Base<'a>,
            account_id: &'a str,
            saved_at: i64,
        }
        #[derive(Serialize)]
        struct Google<'a> {
            #[serde(flatten)]
            base: Base<'a>,
            email: Option<&'a str>,
            saved_at: i64,
        }
        let base = Base {
            access_token: &self.access_token,
            refresh_token: &self.refresh_token,
            expires_at_ms: self.expires_at_ms,
        };
        Ok(match adapter {
            OAuth::Anthropic => file_json(&Claude {
                base,
                account_uuid: self.account.as_deref(),
                saved_at_ms: now,
            }),
            OAuth::Codex => file_json(&Codex {
                base,
                account_id: self.account.as_deref().ok_or(AuthError::MissingField)?,
                saved_at: now,
            }),
            OAuth::Antigravity => file_json(&Google {
                base,
                email: self.account.as_deref(),
                saved_at: now,
            }),
            OAuth::Copilot => return Err(AuthError::WrongFlow),
        })
    }
}

/// Only `user_code`, the verification URI and timing may be sent to a client.
#[derive(Clone)]
pub struct DeviceCode {
    pub user_code: String,
    pub verification_uri: String,
    pub interval_ms: u64,
    pub expires_in_ms: u64,
    device: String,
}

impl fmt::Debug for DeviceCode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("DeviceCode")
            .field("interval_ms", &self.interval_ms)
            .field("expires_in_ms", &self.expires_in_ms)
            .finish_non_exhaustive()
    }
}

fn domain(host: &str) -> Result<&str, AuthError> {
    if host.contains('.')
        && host.len() < 254
        && host.split('.').all(|label| {
            !label.is_empty()
                && label.len() <= 63
                && label
                    .as_bytes()
                    .first()
                    .is_some_and(u8::is_ascii_alphanumeric)
                && label
                    .as_bytes()
                    .last()
                    .is_some_and(u8::is_ascii_alphanumeric)
                && label
                    .bytes()
                    .all(|c| c.is_ascii_alphanumeric() || c == b'-')
        })
    {
        Ok(host)
    } else {
        Err(AuthError::InvalidHost)
    }
}

fn github_url(enterprise: Option<&str>, path: &str) -> Result<String, AuthError> {
    Ok(format!(
        "https://{}{path}",
        enterprise.map(domain).transpose()?.unwrap_or("github.com")
    ))
}

fn copilot_headers(mut request: HttpRequest) -> HttpRequest {
    if let Some(preset) = crate::presets::preset("github-copilot") {
        request.headers.extend(preset.headers.iter().copied());
    }
    request
}

pub fn device_start(
    adapter: OAuth,
    client_id: &str,
    enterprise: Option<&str>,
) -> Result<HttpRequest, AuthError> {
    match adapter {
        OAuth::Codex => Ok(post_json(
            format!("{CODEX_DEVICE_ROOT}/usercode"),
            &DeviceStart { client_id },
        )),
        OAuth::Copilot => Ok(copilot_headers(post_form(
            github_url(enterprise, "/login/device/code")?,
            &[("client_id", client_id), ("scope", "read:user")],
        ))),
        _ => Err(AuthError::WrongFlow),
    }
}

/// The answer that starts a device flow.
#[derive(Default, Deserialize)]
#[serde(default)]
struct DeviceReply {
    #[serde(deserialize_with = "filled")]
    user_code: Option<String>,
    #[serde(deserialize_with = "filled")]
    usercode: Option<String>,
    #[serde(deserialize_with = "filled")]
    verification_uri: Option<String>,
    #[serde(deserialize_with = "filled")]
    device_auth_id: Option<String>,
    #[serde(deserialize_with = "filled")]
    device_code: Option<String>,
    #[serde(deserialize_with = "seconds")]
    interval: Option<i64>,
    #[serde(deserialize_with = "count")]
    expires_in: Option<u64>,
}

impl DeviceCode {
    pub fn parse(adapter: OAuth, status: u16, body: &str) -> Result<Self, AuthError> {
        ok(status)?;
        let reply: DeviceReply = read(body).unwrap_or_default();
        match adapter {
            OAuth::Codex => {
                let seconds = reply.interval.unwrap_or(5).clamp(1, 60).unsigned_abs();
                Ok(Self {
                    user_code: required(reply.user_code.or(reply.usercode))?,
                    verification_uri: "https://auth.openai.com/codex/device".into(),
                    interval_ms: seconds.saturating_mul(1000),
                    expires_in_ms: 900_000,
                    device: required(reply.device_auth_id)?,
                })
            }
            OAuth::Copilot => Ok(Self {
                user_code: required(reply.user_code)?,
                verification_uri: required(reply.verification_uri)?,
                interval_ms: reply
                    .interval
                    .unwrap_or(5)
                    .max(5)
                    .unsigned_abs()
                    .saturating_mul(1000),
                expires_in_ms: reply.expires_in.unwrap_or(900).saturating_mul(1000),
                device: required(reply.device_code)?,
            }),
            _ => Err(AuthError::WrongFlow),
        }
    }

    pub fn poll(
        &self,
        adapter: OAuth,
        client_id: &str,
        enterprise: Option<&str>,
    ) -> Result<HttpRequest, AuthError> {
        match adapter {
            OAuth::Codex => Ok(post_json(
                format!("{CODEX_DEVICE_ROOT}/token"),
                &DeviceAsk {
                    device_auth_id: &self.device,
                    user_code: &self.user_code,
                },
            )),
            OAuth::Copilot => Ok(copilot_headers(post_form(
                github_url(enterprise, "/login/oauth/access_token")?,
                &[
                    ("client_id", client_id),
                    ("device_code", &self.device),
                    ("grant_type", "urn:ietf:params:oauth:grant-type:device_code"),
                ],
            ))),
            _ => Err(AuthError::WrongFlow),
        }
    }
}

#[derive(Clone)]
pub struct CodeGrant {
    code: String,
    verifier: String,
}
impl fmt::Debug for CodeGrant {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("CodeGrant").finish_non_exhaustive()
    }
}
impl CodeGrant {
    pub fn exchange(&self, client: &ClientCredentials<'_>) -> Result<HttpRequest, AuthError> {
        exchange(
            OAuth::Codex,
            client,
            &self.code,
            &self.verifier,
            CODEX_DEVICE_REDIRECT,
            "",
        )
    }
}

#[derive(Clone, Debug)]
pub enum DevicePoll<T> {
    Pending { extra_wait_ms: u64 },
    Authorized(T),
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexGrant {
    #[serde(deserialize_with = "filled")]
    authorization_code: Option<String>,
    #[serde(deserialize_with = "filled")]
    code_verifier: Option<String>,
}

pub fn codex_poll(status: u16, body: &str) -> Result<DevicePoll<CodeGrant>, AuthError> {
    if matches!(status, 403 | 404) {
        return Ok(DevicePoll::Pending { extra_wait_ms: 0 });
    }
    ok(status)?;
    let grant: CodexGrant = read(body).unwrap_or_default();
    Ok(DevicePoll::Authorized(CodeGrant {
        code: required(grant.authorization_code)?,
        verifier: required(grant.code_verifier)?,
    }))
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum AccountType {
    #[default]
    Individual,
    Business,
    Enterprise,
}

#[derive(Clone, Serialize, Deserialize)]
pub struct CopilotOAuth {
    pub oauth_token: String,
    pub refresh_token: Option<String>,
    pub account_type: AccountType,
    pub created_at: i64,
}

impl fmt::Debug for CopilotOAuth {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("CopilotOAuth")
            .field("account_type", &self.account_type)
            .finish_non_exhaustive()
    }
}
impl CopilotOAuth {
    pub fn read_file(bytes: &[u8]) -> Result<Self, AuthError> {
        let result: Self = serde_json::from_slice(bytes).map_err(|_| AuthError::MissingField)?;
        if result.oauth_token.trim().is_empty() {
            return Err(AuthError::MissingField);
        }
        Ok(result)
    }
    pub fn file_bytes(&self) -> Vec<u8> {
        file_json(self)
    }
}

pub fn copilot_poll(
    status: u16,
    body: &str,
    account_type: AccountType,
    now: i64,
) -> Result<DevicePoll<CopilotOAuth>, AuthError> {
    ok(status)?;
    let reply: TokenReply = read(body).unwrap_or_default();
    if let Some(oauth_token) = reply.access_token {
        return Ok(DevicePoll::Authorized(CopilotOAuth {
            oauth_token,
            refresh_token: reply.refresh_token,
            account_type,
            created_at: now,
        }));
    }
    match reply.error.as_deref() {
        Some("authorization_pending") => Ok(DevicePoll::Pending { extra_wait_ms: 0 }),
        Some("slow_down") => Ok(DevicePoll::Pending {
            extra_wait_ms: 5000,
        }),
        Some("expired_token") => Err(AuthError::Expired),
        Some("access_denied") => Err(AuthError::Denied),
        _ => Err(AuthError::MissingField),
    }
}

pub fn copilot_cache_account(oauth: &str) -> String {
    let mut out = String::from("github-oauth:");
    for byte in Sha256::digest(oauth.as_bytes()) {
        let _ = write!(out, "{byte:02x}");
    }
    out
}

pub fn copilot_exchange(oauth: &str, enterprise: Option<&str>) -> Result<HttpRequest, AuthError> {
    let root = enterprise.map(domain).transpose()?.unwrap_or("github.com");
    Ok(copilot_headers(bearer_get(
        format!("https://api.{root}/copilot_internal/v2/token"),
        oauth,
    )))
}

#[derive(Clone)]
pub struct CopilotLease {
    pub token: String,
    pub api_base: String,
    pub expires_at_ms: i64,
    pub refresh_at_ms: i64,
    pub sku: Option<String>,
}

impl fmt::Debug for CopilotLease {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("CopilotLease")
            .field("expires_at_ms", &self.expires_at_ms)
            .field("refresh_at_ms", &self.refresh_at_ms)
            .finish_non_exhaustive()
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct LeaseReply {
    #[serde(deserialize_with = "filled")]
    token: Option<String>,
    #[serde(deserialize_with = "seconds")]
    expires_at: Option<i64>,
    #[serde(deserialize_with = "seconds")]
    refresh_in: Option<i64>,
    #[serde(deserialize_with = "object")]
    endpoints: Endpoints,
    #[serde(deserialize_with = "filled")]
    sku: Option<String>,
    #[serde(deserialize_with = "filled")]
    access_type_sku: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Endpoints {
    #[serde(deserialize_with = "filled")]
    api: Option<String>,
}

impl CopilotLease {
    /// `accept_host` is the host policy for API endpoints announced by the token service.
    pub fn parse(
        status: u16,
        body: &str,
        account: AccountType,
        enterprise: Option<&str>,
        now: i64,
        accept_host: impl Fn(&str) -> bool,
    ) -> Result<Self, AuthError> {
        ok(status)?;
        let reply: LeaseReply = read(body).unwrap_or_default();
        let token = required(reply.token)?;
        let hard = reply
            .expires_at
            .ok_or(AuthError::MissingField)?
            .saturating_mul(1000);
        let refresh = reply.refresh_in.map_or(hard, |s| {
            hard.min(now.saturating_add(s.saturating_mul(1000)))
        });
        let fallback = if let Some(host) = enterprise {
            format!("copilot-api.{}", domain(host)?)
        } else {
            match account {
                AccountType::Individual => "api.individual.githubcopilot.com",
                _ => "api.business.githubcopilot.com",
            }
            .into()
        };
        let host = reply
            .endpoints
            .api
            .as_deref()
            .and_then(|s| s.strip_prefix("https://"))
            .map(|s| s.trim_end_matches('/'))
            .map(|s| s.strip_suffix("/v1").unwrap_or(s))
            .filter(|s| domain(s).is_ok() && accept_host(s))
            .unwrap_or(&fallback);
        Ok(Self {
            token,
            api_base: format!("https://{host}/v1"),
            expires_at_ms: hard,
            refresh_at_ms: refresh.saturating_sub(REFRESH_MARGIN_MS),
            sku: reply.sku.or(reply.access_type_sku),
        })
    }
}

/// Whether each account of this provider keeps an API key in its own file.
pub fn saves_key(provider: &str) -> bool {
    matches!(
        provider,
        "zai"
            | "zai-coding-plan"
            | "alibaba-coding-plan"
            | "alibaba-token-plan"
            | "openrouter"
            | "opencode-go"
    )
}

/// The API key in an account file.
pub fn read_key(bytes: &[u8]) -> Option<String> {
    #[derive(Deserialize)]
    struct Saved {
        #[serde(deserialize_with = "filled")]
        api_key: Option<String>,
    }
    let saved: Saved = serde_json::from_slice(bytes).ok()?;
    saved.api_key
}

/// The account file of an API key.
pub fn key_file(key: &str, now: i64) -> Vec<u8> {
    #[derive(Serialize)]
    struct Saved<'a> {
        api_key: &'a str,
        saved_at: i64,
    }
    file_json(&Saved {
        api_key: key,
        saved_at: now,
    })
}
