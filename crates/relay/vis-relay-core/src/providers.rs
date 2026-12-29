//! Provider credentials and short-lived provider tokens never enter a grant.
use super::{Body, Config, Header, Headers, Host, Post, Response, Unavailable, Var, answer, var};
use base64::{
    Engine,
    engine::general_purpose::{STANDARD, URL_SAFE_NO_PAD},
};
use ring::{
    digest::{SHA256, digest},
    rand::SystemRandom,
    signature::{self, EcdsaKeyPair, RsaKeyPair},
};
use serde::{Deserialize, Serialize};
use std::cell::RefCell;
use vis_contract::{foreign, push::ApnsEnvironment};

const OAUTH: &str = "https://oauth2.googleapis.com/token";
fn der(s: &str) -> Option<Vec<u8>> {
    let raw = s
        .trim()
        .strip_prefix("-----BEGIN PRIVATE KEY-----")?
        .strip_suffix("-----END PRIVATE KEY-----")?
        .replace("\\n", "");
    let bytes = STANDARD
        .decode(raw.split_whitespace().collect::<String>())
        .ok()?;
    (!bytes.is_empty()).then_some(bytes)
}

/// The key file of a Google service account.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ServiceAccount {
    #[serde(deserialize_with = "foreign::trimmed")]
    project_id: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    client_email: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    private_key: Option<String>,
}

/// The answer of the authorization server of Google.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Access {
    #[serde(deserialize_with = "foreign::trimmed")]
    access_token: Option<String>,
}

/// The refusal of Apple.
#[derive(Default, Deserialize)]
#[serde(default)]
struct AppleAnswer {
    #[serde(deserialize_with = "foreign::filled")]
    reason: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct GoogleAnswer {
    #[serde(deserialize_with = "foreign::object")]
    error: GoogleError,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct GoogleError {
    #[serde(deserialize_with = "foreign::rows")]
    details: Vec<GoogleDetail>,
    #[serde(deserialize_with = "foreign::filled")]
    status: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct GoogleDetail {
    #[serde(rename = "errorCode", deserialize_with = "foreign::filled")]
    error_code: Option<String>,
}

#[derive(Serialize)]
struct JwtHeader<'a> {
    alg: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    kid: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    typ: Option<&'static str>,
}

#[derive(Serialize)]
struct AppleClaims<'a> {
    iss: &'a str,
    iat: u64,
}

#[derive(Serialize)]
struct GoogleClaims<'a> {
    iss: &'a str,
    scope: &'static str,
    aud: &'static str,
    iat: u64,
    exp: u64,
}

fn encoded(part: &impl Serialize) -> Result<String, Unavailable> {
    let text = serde_json::to_vec(part).map_err(|_| Unavailable)?;
    Ok(URL_SAFE_NO_PAD.encode(text))
}

pub(super) enum Provider {
    Apple {
        topic: String,
        team: String,
        id: String,
        key: Vec<u8>,
    },
    Google {
        project: String,
        email: String,
        key: Vec<u8>,
    },
}

impl Provider {
    pub(super) fn load(env: &Config, apple: bool) -> Option<Self> {
        if apple {
            Some(Self::Apple {
                topic: var(env, Var::RelayApnsTopic)?.into(),
                team: var(env, Var::RelayApnsTeamId)?.into(),
                id: var(env, Var::RelayApnsKeyId)?.into(),
                key: der(var(env, Var::RelayApnsKey)?)?,
            })
        } else {
            let account: ServiceAccount =
                foreign::read(var(env, Var::RelayFcmServiceAccount)?).ok()?;
            Some(Self::Google {
                project: account.project_id?,
                email: account.client_email?,
                key: der(&account.private_key?)?,
            })
        }
    }
    fn jwt(&self, now: u64) -> Result<String, Unavailable> {
        let rng = SystemRandom::new();
        let iat = now / 1000;
        let (input, signature) = match self {
            Self::Apple { id, team, key, .. } => {
                let header = encoded(&JwtHeader {
                    alg: "ES256",
                    kid: Some(id),
                    typ: None,
                })?;
                let claims = encoded(&AppleClaims { iss: team, iat })?;
                let input = format!("{header}.{claims}");
                let pair = EcdsaKeyPair::from_pkcs8(
                    &signature::ECDSA_P256_SHA256_FIXED_SIGNING,
                    key,
                    &rng,
                )
                .map_err(|_| Unavailable)?;
                let sig = pair.sign(&rng, input.as_bytes()).map_err(|_| Unavailable)?;
                (input, sig.as_ref().to_vec())
            }
            Self::Google { email, key, .. } => {
                let header = encoded(&JwtHeader {
                    alg: "RS256",
                    kid: None,
                    typ: Some("JWT"),
                })?;
                let claims = encoded(&GoogleClaims {
                    iss: email,
                    scope: "https://www.googleapis.com/auth/firebase.messaging",
                    aud: OAUTH,
                    iat,
                    exp: iat.saturating_add(3600),
                })?;
                let input = format!("{header}.{claims}");
                let pair = RsaKeyPair::from_pkcs8(key).map_err(|_| Unavailable)?;
                let mut sig = vec![0; pair.public().modulus_len()];
                pair.sign(
                    &signature::RSA_PKCS1_SHA256,
                    &rng,
                    input.as_bytes(),
                    &mut sig,
                )
                .map_err(|_| Unavailable)?;
                (input, sig)
            }
        };
        Ok(format!("{input}.{}", URL_SAFE_NO_PAD.encode(signature)))
    }
    async fn authorization(
        &self,
        host: &impl Host,
        cache: &Tokens,
        now: u64,
    ) -> Result<String, Unavailable> {
        let (slot, owner, key, minutes) = match self {
            Self::Apple { team, id, key, .. } => (&cache.apple, format!("{team}:{id}"), key, 45u64),
            Self::Google { email, key, .. } => (&cache.google, email.clone(), key, 50u64),
        };
        let fingerprint = digest(&SHA256, key);
        if let Some(token) = slot.borrow().as_ref()
            && token.owner == owner
            && token.fingerprint.as_ref() == fingerprint.as_ref()
            && now < token.until
        {
            return Ok(token.value.clone());
        }
        let jwt = self.jwt(now)?;
        let value = match self {
            Self::Apple { .. } => format!("bearer {jwt}"),
            Self::Google { .. } => {
                let (status, body) = host.post(Post {
                    url: OAUTH.into(),
                    headers: [(Header::ContentType, "application/x-www-form-urlencoded".into())].into(),
                    body: format!("grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer&assertion={jwt}"),
                }).await?;
                if !(200..300).contains(&status) {
                    return Err(Unavailable);
                }
                let reply: Access = foreign::read(&body).map_err(|_| Unavailable)?;
                format!("Bearer {}", reply.access_token.ok_or(Unavailable)?)
            }
        };
        slot.replace(Some(Token {
            owner,
            fingerprint,
            until: now.saturating_add(minutes.saturating_mul(60_000)),
            value: value.clone(),
        }));
        Ok(value)
    }
}

struct Token {
    owner: String,
    fingerprint: ring::digest::Digest,
    until: u64,
    value: String,
}

#[derive(Default)]
pub(super) struct Tokens {
    apple: RefCell<Option<Token>>,
    google: RefCell<Option<Token>>,
}

pub(super) struct Delivery<'a> {
    pub provider: Provider,
    pub token: &'a str,
    pub collapse: Option<&'a str>,
    pub payload: String,
    pub cache: &'a Tokens,
    pub now: u64,
}

struct Outcome {
    status: u16,
    reason: String,
}

impl Delivery<'_> {
    async fn post(&self, host: &impl Host, env: ApnsEnvironment) -> Outcome {
        let Ok(auth) = self
            .provider
            .authorization(host, self.cache, self.now)
            .await
        else {
            return Outcome {
                status: 0,
                reason: "oauth-failed".into(),
            };
        };
        let request = self.request(auth, env);
        let Ok((status, body)) = host.post(request).await else {
            return Outcome {
                status: 0,
                reason: "transport-error".into(),
            };
        };
        Outcome {
            status,
            reason: self.reason(&body),
        }
    }

    fn request(&self, auth: String, env: ApnsEnvironment) -> Post {
        let mut headers = Headers::from([
            (Header::Authorization, auth.into()),
            (Header::ContentType, "application/json".into()),
        ]);
        let url = match &self.provider {
            Provider::Apple { topic, .. } => {
                headers.insert(Header::ApnsTopic, topic.clone());
                headers.insert(Header::ApnsPushType, "alert");
                headers.insert(Header::ApnsPriority, "10");
                if let Some(id) = self.collapse {
                    let end = id.floor_char_boundary(id.len().min(64));
                    let id = id.get(..end).unwrap_or_default();
                    headers.insert(Header::ApnsCollapseId, id.to_owned());
                }
                let domain = match env {
                    ApnsEnvironment::Production => "api.push.apple.com",
                    ApnsEnvironment::Sandbox => "api.sandbox.push.apple.com",
                };
                format!("https://{domain}/3/device/{}", self.token)
            }
            Provider::Google { project, .. } => {
                format!("https://fcm.googleapis.com/v1/projects/{project}/messages:send")
            }
        };
        Post {
            url,
            headers,
            body: self.payload.clone(),
        }
    }

    fn reason(&self, body: &str) -> String {
        let reason = match self.provider {
            Provider::Apple { .. } => {
                foreign::read::<AppleAnswer>(body)
                    .unwrap_or_default()
                    .reason
            }
            Provider::Google { .. } => {
                let GoogleError { details, status } = foreign::read::<GoogleAnswer>(body)
                    .unwrap_or_default()
                    .error;
                let first = details.into_iter().next();
                first.and_then(|detail| detail.error_code).or(status)
            }
        };
        reason.unwrap_or_default()
    }

    async fn attempt(&self, host: &impl Host, env: ApnsEnvironment) -> Outcome {
        let first = self.post(host, env).await;
        if first.status != 0 && first.status < 500 {
            return first;
        }
        host.delay(250).await;
        self.post(host, env).await
    }
    pub(super) async fn send(
        &self,
        host: &impl Host,
        mut env: ApnsEnvironment,
        truncated: bool,
    ) -> Response {
        let apple = matches!(self.provider, Provider::Apple { .. });
        let mut result = self.attempt(host, env).await;
        if apple
            && result.status != 200
            && matches!(
                result.reason.as_str(),
                "BadDeviceToken" | "BadEnvironmentKeyInToken"
            )
        {
            let other = env.other();
            let second = self.attempt(host, other).await;
            if second.status == 200 {
                result = second;
                env = other;
            }
        }
        let Outcome { status, reason } = result;
        if status == 200 {
            return Response {
                status,
                body: Body::Delivery(answer::Delivery {
                    is_delivered: true,
                    status,
                    reason: String::new(),
                    is_truncated: Some(truncated),
                    environment: Some(env),
                    is_dead: false,
                }),
            };
        }
        let dead = status == 410
            || if apple {
                matches!(
                    reason.as_str(),
                    "BadDeviceToken" | "Unregistered" | "DeviceTokenNotForTopic"
                )
            } else {
                status == 404 || matches!(reason.as_str(), "UNREGISTERED" | "NOT_FOUND")
            };
        Response {
            status: if dead { 410 } else { 502 },
            body: Body::Delivery(answer::Delivery {
                is_delivered: false,
                status,
                reason,
                is_truncated: None,
                environment: None,
                is_dead: dead,
            }),
        }
    }
}
