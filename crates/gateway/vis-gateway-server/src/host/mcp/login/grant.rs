//! Grants that need no person (SEP-1046, SEP-1933, SEP-990): the client gets the
//! token by itself, with no browser.

use super::{
    Found, Login, Reply, SignIn, Target, client_auth, client_auth_method, dpop, error_code, now,
    protected, refuse,
    shapes::{ClientAuth, ServerMeta, TokenAnswer},
    signed_in, wants_dpop,
};
use std::path::PathBuf;
use vis_contract::config::McpGrant;
use vis_gateway_core::{
    ApiError,
    mcp::{Definition, fault},
    store::SettingOwner,
};
use vis_llm_providers::ports::Headers;
use vis_mcp::{HttpMcp, challenge_param};

const JWT_BEARER: &str = "urn:ietf:params:oauth:grant-type:jwt-bearer";

/// A refusal of the `auth` block of `server`, in the words of Vis.
fn failure(server: &str, message: &str) -> ApiError {
    fault(
        400,
        "mcp/oauth-failed",
        format!("MCP server '{server}': {message}"),
    )
}

/// The value of `key` when it is not an environment reference that the
/// gateway did not resolve.
fn plain<'a>(
    server: &str,
    key: &str,
    value: Option<&'a String>,
) -> Result<Option<&'a str>, ApiError> {
    match value {
        Some(value) if value.contains("${") => Err(failure(
            server,
            &format!("`auth.{key}` names an environment variable that the gateway does not set."),
        )),
        value => Ok(value.map(String::as_str)),
    }
}

/// A secret of the `auth` block: its text, or the path of the file that has it.
struct Secret<'a> {
    key: &'static str,
    text: Option<&'a String>,
    file: Option<&'a String>,
}

async fn read_file(path: PathBuf) -> Option<String> {
    crate::host::spawn_blocking(move || {
        use std::io::Read;
        let mut text = String::new();
        std::fs::File::open(path)
            .ok()?
            .take(64 * 1024)
            .read_to_string(&mut text)
            .ok()?;
        Some(text.trim().to_owned())
    })
    .await
    .ok()
    .flatten()
    .filter(|text| !text.is_empty())
}

/// One run of a grant for a server.
struct Request<'a> {
    owner: &'a SettingOwner,
    server: &'a str,
    target: &'a Target,
    grant: McpGrant,
    found: &'a Found,
    scope: Option<&'a str>,
}

impl Request<'_> {
    fn failure(&self, message: &str) -> ApiError {
        failure(self.server, message)
    }

    /// The text of `secret`. A file is read for each grant: a platform replaces a
    /// workload token while the gateway runs. Only a server of the user settings can
    /// name a file.
    async fn text(&self, secret: Secret<'_>) -> Result<String, ApiError> {
        let Secret { key, text, file } = secret;
        if let Some(value) = plain(self.server, key, text)? {
            return Ok(value.into());
        }
        let path = file.ok_or_else(|| {
            let grant = self.grant.word();
            self.failure(&format!("`auth` has no `{key}` for the grant `{grant}`."))
        })?;
        if *self.owner != SettingOwner::Global {
            return Err(self.failure(&format!(
                "only a server of the user settings can read `auth.{key}_file`."
            )));
        }
        read_file(path.into())
            .await
            .ok_or_else(|| self.failure(&format!("cannot read `auth.{key}_file`.")))
    }

    /// The answer of `step` when it has a token.
    fn granted(&self, step: &str, reply: Reply) -> Result<(String, TokenAnswer), ApiError> {
        let mut answer = reply.answer;
        let token = answer
            .as_mut()
            .filter(|_| reply.status < 400)
            .and_then(|answer| answer.access_token.take());
        match (token, answer) {
            (Some(token), Some(answer)) => Ok((token, answer)),
            (_, answer) => Err(self.failure(&format!(
                "the {step} answered HTTP {}{}.",
                reply.status,
                error_code(answer.as_ref())
            ))),
        }
    }

    /// The client assertion that a private key signs (private_key_jwt).
    async fn signed_client(&self, key: Secret<'_>) -> Result<String, ApiError> {
        let auth = &self.target.auth;
        let pem = self.text(key).await?;
        let client = auth.client_id.as_deref().ok_or_else(|| {
            let grant = self.grant.word();
            self.failure(&format!(
                "`auth` has no `client_id` for the grant `{grant}`."
            ))
        })?;
        let algorithm = auth.signing_algorithm.as_deref();
        dpop::client_assertion(client, &self.found.issuer, &pem, algorithm, now())
            .map_err(|refusal| self.failure(&refusal.text()))
    }

    /// How the client authenticates at the token endpoint: a client assertion that its
    /// private key signs, else its ID and its secret.
    async fn client(
        &self,
        endpoint: &str,
    ) -> Result<(Vec<(&'static str, String)>, Headers), ApiError> {
        let auth = &self.target.auth;
        let secret = self.target.secret(&self.found.issuer, endpoint)?;
        let mut headers = Headers::new();
        let key = Secret {
            key: "private_key",
            text: auth.private_key.as_ref(),
            file: auth.private_key_file.as_ref(),
        };
        if key.text.is_some() || key.file.is_some() {
            let kind = "urn:ietf:params:oauth:client-assertion-type:jwt-bearer";
            let fields = vec![
                ("client_assertion_type", kind.into()),
                ("client_assertion", self.signed_client(key).await?),
            ];
            return Ok((fields, headers));
        }
        let mut fields = Vec::new();
        if let Some(client) = &auth.client_id {
            let method = client_auth_method(&self.found.server, secret);
            client_auth(method, client, secret, &mut fields, &mut headers)?;
        }
        let owned = fields
            .into_iter()
            .map(|(key, value)| (key, value.to_owned()));
        Ok((owned.collect(), headers))
    }
}

impl Login {
    /// The token endpoint of the identity provider of `request`.
    async fn identity_endpoint(&self, request: &Request<'_>) -> Result<String, ApiError> {
        let auth = &request.target.auth;
        let endpoint = match (&auth.idp_token_endpoint, &auth.idp_issuer) {
            (Some(endpoint), _) => Some(endpoint.clone()),
            (None, Some(idp)) => {
                let base = idp.trim_end_matches('/');
                let url = format!("{base}/.well-known/openid-configuration");
                let found = self.get::<ServerMeta>(&url).await.ok().flatten();
                found.and_then(|provider| provider.token_endpoint)
            }
            (None, None) => None,
        };
        endpoint
            .filter(|url| protected(url).is_some())
            .ok_or_else(|| request.failure("found no token endpoint of the identity provider."))
    }

    /// Exchange the identity token of the person at the identity provider for an
    /// ID-JAG: a grant for the authorization server and the MCP server of `request`
    /// (SEP-990, RFC 8693).
    async fn id_jag(&self, request: &Request<'_>) -> Result<String, ApiError> {
        let auth = &request.target.auth;
        let endpoint = self.identity_endpoint(request).await?;
        let subject = request.text(Secret {
            key: "idp_id_token",
            text: auth.idp_id_token.as_ref(),
            file: auth.idp_id_token_file.as_ref(),
        });
        let subject = subject.await?;
        let mut fields = vec![
            (
                "grant_type",
                "urn:ietf:params:oauth:grant-type:token-exchange",
            ),
            (
                "requested_token_type",
                "urn:ietf:params:oauth:token-type:id-jag",
            ),
            ("subject_token", subject.as_str()),
            (
                "subject_token_type",
                "urn:ietf:params:oauth:token-type:id_token",
            ),
            ("audience", &request.found.issuer),
            ("resource", &request.found.audience),
        ];
        if let Some(scope) = request.scope {
            fields.push(("scope", scope));
        }
        let mut headers = Headers::new();
        if let Some(client) = &auth.idp_client_id {
            let secret = auth.idp_client_secret.as_ref();
            let secret = plain(request.server, "idp_client_secret", secret)?;
            let method = if secret.is_some() {
                ClientAuth::ClientSecretBasic
            } else {
                ClientAuth::None
            };
            client_auth(method, client, secret, &mut fields, &mut headers)?;
        }
        let reply = self
            .token_request(&endpoint, &headers, &fields, None)
            .await?;
        let (token, _) = request.granted("identity provider", reply)?;
        Ok(token)
    }

    /// Get a token for `def` with the grant of its `auth` block and save it. One
    /// token request: a refusal is the answer, with no second try and no other grant.
    pub(in crate::host::mcp) async fn grant(
        &self,
        owner: &SettingOwner,
        def: &Definition,
        transport: &HttpMcp,
    ) -> Result<String, ApiError> {
        let target = Target::of(def)?;
        let auth = &target.auth;
        let grant = auth
            .grant
            .ok_or_else(|| refuse("no grant without a person"))?;
        let challenge = transport.challenge(&target.url);
        let challenge = challenge.as_deref();
        let hint = challenge.and_then(|c| challenge_param(c, "resource_metadata"));
        let found = self.metadata(&target.url, hint).await?;
        let endpoint = found.token_endpoint()?;
        let scope = self
            .scope(owner, &def.name, &target, challenge, &found)
            .await;
        let request = Request {
            owner,
            server: &def.name,
            target: &target,
            grant,
            found: &found,
            scope: scope.as_deref(),
        };
        let (client, headers) = request.client(endpoint).await?;
        let assertion = match grant {
            McpGrant::ClientCredentials => None,
            McpGrant::JwtBearer => {
                let secret = Secret {
                    key: "assertion",
                    text: auth.assertion.as_ref(),
                    file: auth.assertion_file.as_ref(),
                };
                Some(request.text(secret).await?)
            }
            McpGrant::EnterpriseManaged => Some(self.id_jag(&request).await?),
        };
        let mut fields: Vec<(&str, &str)> = client
            .iter()
            .map(|(key, value)| (*key, value.as_str()))
            .collect();
        if let Some(assertion) = &assertion {
            fields.push(("grant_type", JWT_BEARER));
            fields.push(("assertion", assertion));
        } else {
            fields.push(("grant_type", "client_credentials"));
        }
        if let Some(scope) = &scope {
            fields.push(("scope", scope));
        }
        fields.push(("resource", &found.audience));
        let key = if wants_dpop(auth, challenge, &found) {
            Some(dpop::Key::generate().ok_or_else(|| refuse("cannot make a proof"))?)
        } else {
            None
        };
        let reply = self
            .token_request(endpoint, &headers, &fields, key.as_ref())
            .await?;
        let (access, answer) = request.granted("token endpoint", reply)?;
        // A grant has no refresh token: it runs again.
        let answer = TokenAnswer {
            access_token: Some(access.clone()),
            refresh_token: None,
            ..answer
        };
        let previous = SignIn {
            grant: Some(grant),
            client_id: auth.client_id.clone(),
            token_endpoint: Some(endpoint.into()),
            requested_scope: scope.clone(),
            server_url: Some(target.url.clone()),
            resource: Some(found.audience.clone()),
            issuer: Some(found.issuer.clone()),
            ..SignIn::default()
        };
        let row = signed_in(&previous, answer, key.as_ref())?;
        self.save(owner, &def.name, &row).await?;
        Ok(access)
    }
}
