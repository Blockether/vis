//! Gateway routes used by Settings. No credentials are stored by this client.

use crate::{Client, Error, client::encoded};
use reqwest::{Method, RequestBuilder};
use serde_json::{Value, json};
use std::time::Duration;

const READ: Duration = Duration::from_secs(5);
const MUTATE: Duration = Duration::from_secs(15);
const RELOAD: Duration = Duration::from_secs(120);

#[derive(Clone, Copy, Default)]
pub struct Scope<'a> {
    pub name: &'a str,
    pub target_id: Option<&'a str>,
}

impl<'a> Scope<'a> {
    fn effective(self) -> &'a str {
        if self.name.is_empty() {
            "global"
        } else {
            self.name
        }
    }
    fn query(self, req: RequestBuilder) -> RequestBuilder {
        let name = self.effective();
        let req = if name == "global" && self.target_id.is_none() {
            req
        } else {
            req.query(&[("scope", name)])
        };
        if let Some(id) = self.target_id {
            req.query(&[("target_id", id)])
        } else {
            req
        }
    }

    fn body(self, mut data: Value) -> Value {
        let name = self.effective();
        data["scope"] = json!(name);
        if let Some(id) = self.target_id {
            data["target_id"] = json!(id);
        }
        data
    }
}

#[derive(Clone, Copy)]
pub enum SettingWrite<'a> {
    Toggle,
    Cycle,
    Value(&'a Value),
    Inherit,
}

#[derive(Clone, Copy)]
pub enum ProviderRead {
    Status,
    Limits,
    Models { show_all: bool },
}

pub enum ProviderChange<'a> {
    Thinking {
        provider: &'a str,
        setting: &'a str,
        value: &'a Value,
    },
}

#[derive(Clone, Copy)]
pub enum AuthOwner<'a> {
    /// The primary account of a provider.
    Provider(&'a str),
    /// One account of a provider that the person chose: provider id, account id.
    Account(&'a str, &'a str),
    Mcp(&'a str, Scope<'a>),
}

/// A session pin as text: `provider/model` or `provider@label/model`.
/// The model may hold `/`; a label never holds `/` or `@`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Pin {
    pub provider: String,
    /// The account label, or `None` when the router picks the account.
    pub label: Option<String>,
    pub model: String,
}

impl Pin {
    /// Read pin text; `None` when the text is not a pin.
    pub fn parse(text: &str) -> Option<Self> {
        let (head, model) = text.split_once('/')?;
        let (provider, label) = match head.split_once('@') {
            Some((provider, label)) => (provider, Some(label)),
            None => (head, None),
        };
        let word = |s: &str| !s.is_empty() && !s.contains(char::is_whitespace);
        let trimmed = |s: &str| !s.is_empty() && s.trim() == s;
        (word(provider) && trimmed(model) && label.is_none_or(trimmed)).then(|| Self {
            provider: provider.to_owned(),
            label: label.map(str::to_owned),
            model: model.to_owned(),
        })
    }
}

impl std::fmt::Display for Pin {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.label {
            Some(label) => write!(f, "{}@{label}/{}", self.provider, self.model),
            None => write!(f, "{}/{}", self.provider, self.model),
        }
    }
}

#[derive(Clone, Copy)]
pub enum AuthStep<'a> {
    /// `purpose` picks a second sign-in of the provider, such as `console`.
    Start {
        session: Option<&'a str>,
        purpose: Option<&'a str>,
    },
    Poll {
        flow_id: &'a str,
    },
    Redirect {
        flow_id: &'a str,
        url: &'a str,
    },
    /// `fields` are the extra inputs that the flow listed, by their id.
    ApiKey {
        flow_id: &'a str,
        key: &'a str,
        fields: &'a [(String, String)],
    },
    /// The person's answer to `confirm-account`: the same account or a new one.
    Confirm {
        flow_id: &'a str,
        same: bool,
    },
    Cancel {
        flow_id: &'a str,
    },
    Logout {
        session: Option<&'a str>,
        purpose: Option<&'a str>,
    },
}

pub enum McpChange<'a> {
    Save(&'a Value),
    /// Write a server and keep the saved values of the named env values and headers.
    Edit {
        server: &'a Value,
        keep_env: &'a [String],
        keep_headers: &'a [String],
    },
    Test(&'a Value),
    Delete,
    Enable(bool),
    Kill,
    Start,
}

pub enum AutomationAction<'a> {
    Runs,
    Enable(bool),
    Run,
    Secret(&'a str),
    Delete,
}

/// Match a browser redirect to the original loopback destination and OAuth state.
pub struct CallbackTarget {
    redirect: String,
    authority: String,
    path: String,
    state: String,
    pub port: u16,
}

fn query(input: &str) -> Option<std::collections::BTreeMap<String, String>> {
    if input.len() > 8192 {
        return None;
    }
    let decode = |part: &str| {
        let mut bytes = Vec::new();
        let mut input = part.bytes();
        while let Some(b) = input.next() {
            bytes.push(match b {
                b'+' => b' ',
                b'%' => {
                    let hi = char::from(input.next()?).to_digit(16)?;
                    let lo = char::from(input.next()?).to_digit(16)?;
                    ((hi * 16) + lo) as u8
                }
                other => other,
            });
        }
        String::from_utf8(bytes).ok()
    };
    let mut out = std::collections::BTreeMap::new();
    for pair in input.split('&') {
        let (key, value) = pair.split_once('=').unwrap_or((pair, ""));
        if out.insert(decode(key)?, decode(value)?).is_some() {
            return None;
        }
    }
    Some(out)
}

/// The opener may open only URLs with a browser scheme and no user credentials.
pub fn browser_url(input: &str) -> Option<&str> {
    let url = reqwest::Url::parse(input).ok()?;
    (matches!(url.scheme(), "http" | "https")
        && url.host().is_some()
        && url.username().is_empty()
        && url.password().is_none())
    .then_some(input)
}

impl CallbackTarget {
    pub fn from_flow(flow: &Value) -> Option<Self> {
        let auth = reqwest::Url::parse(browser_url(flow["url"].as_str()?)?).ok()?;
        let params = query(auth.query()?)?;
        let redirect = flow["redirect_uri"]
            .as_str()
            .or_else(|| params.get("redirect_uri").map(String::as_str))?;
        let state = params.get("state")?.clone();
        if state.trim().is_empty() || redirect.contains(['\n', '\r', '\t']) {
            return None;
        }
        let url = reqwest::Url::parse(browser_url(redirect)?).ok()?;
        let raw = redirect.strip_prefix("http://")?;
        let (authority, path) = raw.split_once('/')?;
        let host = url.host_str()?;
        if !matches!(host, "localhost" | "127.0.0.1")
            || url.query().is_some()
            || url.fragment().is_some()
        {
            return None;
        }
        // Retain the explicit port, including port 80 which the URL parser normalizes away.
        let port = authority
            .strip_prefix(host)?
            .strip_prefix(':')?
            .parse::<u16>()
            .ok()
            .filter(|n| *n > 0)?;
        let path = format!("/{path}");
        if url.path() != path {
            return None;
        }
        Some(Self {
            redirect: redirect.into(),
            authority: authority.into(),
            path,
            state,
            port,
        })
    }

    pub fn redirect(&self, method: &str, host: &str, request_target: &str) -> Option<String> {
        let (path, raw) = request_target.split_once('?')?;
        if method != "GET" || host != self.authority || path != self.path || raw.contains('#') {
            return None;
        }
        let params = query(raw)?;
        if params.get("state")? != &self.state {
            return None;
        }
        let has = |key| params.get(key).is_some_and(|s| !s.trim().is_empty());
        if has("code") == has("error") {
            return None;
        }
        Some(format!("{}?{raw}", self.redirect))
    }
}

fn context(req: RequestBuilder, session: Option<&str>) -> RequestBuilder {
    if let Some(s) = session {
        req.query(&[("context_session_id", s)])
    } else {
        req
    }
}

impl Client {
    async fn settings_json(&self, req: RequestBuilder, timeout: Duration) -> Result<Value, Error> {
        self.send(req.header("Accept", "application/json").timeout(timeout))
            .await?
            .json()
            .await
            .map_err(|_| Error::Decode)
    }

    pub async fn settings(&self, scope: Scope<'_>, session: Option<&str>) -> Result<Value, Error> {
        let req = scope.query(
            self.request(Method::GET, "/v1/settings")
                .query(&[("channel", "tui")]),
        );
        self.settings_json(context(req, session), READ).await
    }

    pub async fn setting(&self, scope: Scope<'_>, id: &str) -> Result<Value, Error> {
        let mut items = self.setting_items(scope, &[id]).await?;
        setting_item(items[id].take())
    }

    pub async fn setting_items(&self, scope: Scope<'_>, ids: &[&str]) -> Result<Value, Error> {
        let req = scope.query(
            self.request(Method::GET, "/v1/settings")
                .query(&[("ids", ids.join(","))]),
        );
        let mut answer = self.settings_json(req, READ).await?;
        answer
            .get_mut("items")
            .filter(|items| items.is_object())
            .map(Value::take)
            .ok_or(Error::Decode)
    }

    pub async fn change_setting(
        &self,
        scope: Scope<'_>,
        id: &str,
        change: SettingWrite<'_>,
    ) -> Result<Value, Error> {
        let body = match change {
            SettingWrite::Toggle => json!({"id":id,"action":"toggle"}),
            SettingWrite::Cycle => json!({"id":id,"action":"cycle"}),
            SettingWrite::Value(value) => json!({"id":id,"action":"value","value":value}),
            SettingWrite::Inherit => json!({"id":id,"action":"inherit"}),
        };
        let req = self
            .request(Method::POST, "/v1/settings")
            .json(&scope.body(body));
        self.settings_json(req, MUTATE).await
    }

    pub async fn preview_setting(&self, id: &str, body: &Value) -> Result<Value, Error> {
        let req = self
            .request(
                Method::POST,
                &format!("/v1/settings/{}/preview", encoded(id)),
            )
            .json(body);
        self.settings_json(req, MUTATE).await
    }

    pub async fn reload_extensions(&self, scope: Scope<'_>) -> Result<Value, Error> {
        let req = self
            .request(Method::POST, "/v1/extensions/reload")
            .json(&scope.body(json!({})));
        self.settings_json(req, RELOAD).await
    }

    pub async fn session_model(&self, session: &str) -> Result<Value, Error> {
        self.state_session_model(session).await
    }

    pub async fn change_session_model(
        &self,
        session: &str,
        pair: Option<(&str, &str)>,
        account: Option<&str>,
    ) -> Result<Value, Error> {
        // `account` only where the person chose one; without it the gateway router picks.
        let mut body = pair.map_or_else(
            || json!({"provider":null,"model":null}),
            |(p, m)| json!({"provider":p,"model":m}),
        );
        if let (Some(account), Some(_)) = (account, pair) {
            body["account"] = json!(account);
        }
        let req = self
            .request(
                Method::PATCH,
                &format!("/v1/sessions/{}/model", encoded(session)),
            )
            .json(&body);
        self.settings_json(req, MUTATE).await
    }

    pub async fn settings_router(
        &self,
        session: Option<&str>,
        refresh: bool,
    ) -> Result<Value, Error> {
        let req = context(self.request(Method::GET, "/v1/router"), session);
        let req = if refresh {
            req.query(&[("probe", "changed")])
        } else {
            req
        };
        self.settings_json(req, if refresh { MUTATE } else { READ })
            .await
    }

    pub async fn change_router(&self, change: ProviderChange<'_>) -> Result<Value, Error> {
        let body = match change {
            ProviderChange::Thinking {
                provider,
                setting,
                value,
            } => json!({"role":"thinking","provider":provider,"setting":setting,"value":value}),
        };
        let req = self.request(Method::PATCH, "/v1/router").json(&body);
        self.settings_json(req, MUTATE).await
    }

    pub async fn provider_presets(&self) -> Result<Value, Error> {
        self.settings_json(self.request(Method::GET, "/v1/provider-presets"), READ)
            .await
    }

    pub async fn provider_add(&self, id: &str, base_url: Option<&str>) -> Result<Value, Error> {
        let body = if let Some(url) = base_url {
            json!({"id":id,"base_url":url})
        } else {
            json!({"id":id})
        };
        self.settings_json(
            self.request(Method::POST, "/v1/providers").json(&body),
            MUTATE,
        )
        .await
    }

    pub async fn provider_remove(&self, id: &str) -> Result<Value, Error> {
        self.settings_json(
            self.request(Method::DELETE, &format!("/v1/providers/{}", encoded(id))),
            MUTATE,
        )
        .await
    }

    pub async fn provider_info(
        &self,
        id: &str,
        session: Option<&str>,
        read: ProviderRead,
    ) -> Result<Value, Error> {
        let kind = match read {
            ProviderRead::Status => "status",
            ProviderRead::Limits => "limits",
            ProviderRead::Models { .. } => "models",
        };
        let req = context(
            self.request(
                Method::GET,
                &format!("/v1/providers/{}/{kind}", encoded(id)),
            ),
            session,
        );
        let req = if let ProviderRead::Models { show_all } = read {
            req.query(&[("show_all", show_all)])
        } else {
            req
        };
        self.settings_json(req, MUTATE).await
    }

    /// Add an account with a label. It starts signed out, last in the account order.
    pub async fn add_provider_account(&self, id: &str, label: &str) -> Result<Value, Error> {
        let req = self
            .request(
                Method::POST,
                &format!("/v1/providers/{}/accounts", encoded(id)),
            )
            .json(&json!({"label":label}));
        self.settings_json(req, MUTATE).await
    }

    /// The limits of one account that the person chose.
    pub async fn provider_account_limits(&self, id: &str, account: &str) -> Result<Value, Error> {
        let req = self.request(
            Method::GET,
            &format!(
                "/v1/providers/{}/accounts/{}/limits",
                encoded(id),
                encoded(account)
            ),
        );
        self.settings_json(req, MUTATE).await
    }

    pub async fn provider_reset(
        &self,
        id: &str,
        account: &str,
        attempt: &str,
    ) -> Result<Value, Error> {
        let req = self
            .request(
                Method::POST,
                &format!("/v1/providers/{}/reset-credits/consume", encoded(id)),
            )
            .json(&json!({"account_id":account,"idempotency_key":attempt}));
        self.settings_json(req, RELOAD).await
    }

    pub async fn mcp_servers(&self, scope: Scope<'_>) -> Result<Value, Error> {
        let req = scope.query(self.request(Method::GET, "/v1/mcp/servers"));
        self.settings_json(req, READ).await
    }

    pub async fn change_mcp(
        &self,
        scope: Scope<'_>,
        name: &str,
        change: McpChange<'_>,
    ) -> Result<Value, Error> {
        let id = encoded(name);
        let req = match change {
            McpChange::Save(spec) | McpChange::Test(spec) => {
                let suffix = if matches!(change, McpChange::Test(_)) {
                    "/actions/test"
                } else {
                    ""
                };
                self.request(Method::POST, &format!("/v1/mcp/servers{suffix}"))
                    .json(&scope.body(json!({"name":name,"server":spec})))
            }
            McpChange::Edit {
                server,
                keep_env,
                keep_headers,
            } => {
                let mut body = json!({"name":name,"server":server});
                if !keep_env.is_empty() {
                    body["keep_env"] = json!(keep_env);
                }
                if !keep_headers.is_empty() {
                    body["keep_headers"] = json!(keep_headers);
                }
                self.request(Method::POST, "/v1/mcp/servers")
                    .json(&scope.body(body))
            }
            McpChange::Delete => {
                scope.query(self.request(Method::DELETE, &format!("/v1/mcp/servers/{id}")))
            }
            McpChange::Enable(enabled) => self
                .request(
                    Method::POST,
                    &format!("/v1/mcp/servers/{id}/actions/enable"),
                )
                .json(&scope.body(json!({"enabled":enabled}))),
            McpChange::Kill => {
                self.request(Method::POST, &format!("/v1/mcp/servers/{id}/actions/kill"))
            }
            McpChange::Start => {
                self.request(Method::POST, &format!("/v1/mcp/servers/{id}/actions/start"))
            }
        };
        self.settings_json(req, MUTATE).await
    }

    pub async fn settings_auth(
        &self,
        owner: AuthOwner<'_>,
        step: AuthStep<'_>,
    ) -> Result<Value, Error> {
        let (root, scope) = match owner {
            AuthOwner::Provider(id) => (format!("/v1/providers/{}", encoded(id)), None),
            AuthOwner::Account(id, account) => (
                format!(
                    "/v1/providers/{}/accounts/{}",
                    encoded(id),
                    encoded(account)
                ),
                None,
            ),
            AuthOwner::Mcp(name, scope) => {
                (format!("/v1/mcp/servers/{}", encoded(name)), Some(scope))
            }
        };
        let (suffix, body, session) = match step {
            AuthStep::Start { session, purpose } => (
                "auth/start",
                scope
                    .map(|s| s.body(json!({})))
                    .or_else(|| purpose.map(|p| json!({"purpose":p}))),
                session,
            ),
            AuthStep::Logout { session, purpose } => (
                "logout",
                scope
                    .map(|s| s.body(json!({})))
                    .or_else(|| purpose.map(|p| json!({"purpose":p}))),
                session,
            ),
            AuthStep::Poll { flow_id } => ("auth/poll", Some(json!({"flow_id":flow_id})), None),
            AuthStep::Cancel { flow_id } => ("auth/cancel", Some(json!({"flow_id":flow_id})), None),
            AuthStep::Confirm { flow_id, same } => (
                "auth/complete",
                Some(json!({"flow_id":flow_id,"confirm":if same { "same" } else { "new" }})),
                None,
            ),
            AuthStep::Redirect { flow_id, url } => (
                "auth/complete",
                Some(if scope.is_some() {
                    json!({"flow_id":flow_id,"input":url})
                } else {
                    json!({"flow_id":flow_id,"redirect_url":url})
                }),
                None,
            ),
            AuthStep::ApiKey {
                flow_id,
                key,
                fields,
            } => {
                let mut body = serde_json::Map::new();
                for (id, value) in fields {
                    body.insert(id.clone(), json!(value));
                }
                body.insert("flow_id".into(), json!(flow_id));
                body.insert("api_key".into(), json!(key));
                ("auth/complete", Some(Value::Object(body)), None)
            }
        };
        let suffix = if suffix == "logout" && scope.is_some() {
            "auth/logout"
        } else {
            suffix
        };
        let req = context(
            self.request(Method::POST, &format!("{root}/{suffix}")),
            session,
        );
        let req = if let Some(body) = body {
            req.json(&body)
        } else {
            req
        };
        let result = self.settings_json(req, MUTATE).await;
        // Authentication responses can echo fields. Use a fixed error for submitted credentials.
        if result.is_err() && matches!(step, AuthStep::ApiKey { .. } | AuthStep::Redirect { .. }) {
            return Err(Error::Http("Authorization failed.".into()));
        }
        result
    }

    pub async fn automations(&self) -> Result<Value, Error> {
        self.settings_json(self.request(Method::GET, "/v1/automations"), READ)
            .await
    }

    pub async fn automation(&self, id: &str, action: AutomationAction<'_>) -> Result<Value, Error> {
        let base = format!("/v1/automations/{}", encoded(id));
        let req = match action {
            AutomationAction::Runs => self
                .request(Method::GET, "/v1/automations/runs")
                .query(&[("automation_id", id), ("limit", "20")]),
            AutomationAction::Enable(enabled) => self
                .request(Method::PATCH, &base)
                .json(&json!({"enabled":enabled})),
            AutomationAction::Run => self
                .request(Method::POST, &format!("{base}/run"))
                .json(&json!({})),
            AutomationAction::Secret(kind) => self
                .request(Method::POST, &format!("{base}/secrets"))
                .json(&json!({"kind":kind})),
            AutomationAction::Delete => self.request(Method::DELETE, &base),
        };
        self.settings_json(req, MUTATE).await
    }
}

/// The setting of one batch item, or its error.
pub fn setting_item(mut item: Value) -> Result<Value, Error> {
    if let Some(status) = item["status"]
        .as_u64()
        .and_then(|s| u16::try_from(s).ok())
        .and_then(|s| reqwest::StatusCode::from_u16(s).ok())
    {
        return Err(Error::Status {
            status,
            code: item["error"]["type"].as_str().map(str::to_owned),
            message: item["error"]["message"]
                .as_str()
                .unwrap_or("Cannot read setting")
                .to_owned(),
        });
    }
    item.get_mut("setting")
        .map(Value::take)
        .ok_or(Error::Decode)
}

#[cfg(test)]
mod callback_tests {
    use super::*;
    #[test]
    fn rejects_other_hosts_paths_methods_and_states() {
        let flow = json!({"url":"https://auth.test/?state=state+one&redirect_uri=http%3A%2F%2Flocalhost%3A9988%2Foauth"});
        let target = CallbackTarget::from_flow(&flow).unwrap();
        assert_eq!(target.port, 9988);
        assert!(
            target
                .redirect(
                    "GET",
                    "localhost:9988",
                    "/oauth?state=state%20one&code=sample"
                )
                .is_some()
        );
        assert!(
            target
                .redirect(
                    "GET",
                    "localhost:9988",
                    "/oauth?state=state+one&error=refused"
                )
                .is_some()
        );
        for (method, host, uri) in [
            (
                "POST",
                "localhost:9988",
                "/oauth?state=state+one&code=sample",
            ),
            (
                "GET",
                "127.0.0.1:9988",
                "/oauth?state=state+one&code=sample",
            ),
            (
                "GET",
                "localhost:9988",
                "/oauth/foo?state=state+one&code=sample",
            ),
            (
                "GET",
                "localhost:9988",
                "/oauth?state=state+two&code=sample",
            ),
            (
                "GET",
                "localhost:9988",
                "/oauth?state=state+one&code=sample&error=no",
            ),
            (
                "GET",
                "localhost:9988",
                "/oauth?state=state+one&%73tate=state+one&code=sample",
            ),
            ("GET", "localhost:9988", "/oauth?state=state+one&code=%zz"),
        ] {
            assert!(target.redirect(method, host, uri).is_none());
        }
        assert!(CallbackTarget::from_flow(&json!({"url":"https://auth.test/?state=x","redirect_uri":"http://localhost:9988@auth.test/oauth"})).is_none());
        assert!(browser_url("file:///somewhere").is_none());
    }
}
