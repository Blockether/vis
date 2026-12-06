mod media;

pub use media::Attachment;

use crate::{model::*, target::Target};
use reqwest::{Method, RequestBuilder, Response, StatusCode, header::HeaderValue};
use serde::de::DeserializeOwned;
use std::time::Duration;
use tokio::sync::OnceCell;

const HEALTH_WAIT: Duration = Duration::from_secs(3);
pub(crate) const READ_WAIT: Duration = Duration::from_secs(5);
pub(crate) const COLD_WAIT: Duration = Duration::from_secs(120);

#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error("not a gateway address: {0}")]
    InvalidAddress(String),
    #[error(
        "Could not connect to the Vis gateway at {endpoint}.\n{reason}\nCheck that the gateway is running. `vis-agent tui` starts a local gateway itself unless --gateway or VIS_GATEWAY_URL names one to connect to; to start one by hand, use `vis-agent gateway start`.\nCheck --gateway / VIS_GATEWAY_URL and the port; for a remote gateway, check network/VPN access."
    )]
    Transport {
        endpoint: String,
        reason: &'static str,
    },
    #[error("gateway is unavailable")]
    Unavailable,
    #[error("gateway protocol is incompatible")]
    Protocol,
    #[error("gateway client registration returned no client_id")]
    NoLease,
    #[error("No provider is configured.")]
    NoProvider,
    #[error("{0}")]
    Http(String),
    #[error("invalid gateway JSON response")]
    Decode,
}

pub struct Client {
    http: reqwest::Client,
    target: Target,
    version: &'static str,
    lease: OnceCell<String>,
}

impl Client {
    pub async fn connect(target: Target, version: &'static str) -> Result<Self, Error> {
        let http = reqwest::Client::builder()
            .connect_timeout(Duration::from_secs(2))
            .http1_only()
            .redirect(reqwest::redirect::Policy::none())
            .build()
            .map_err(|_| Error::Unavailable)?;
        let client = Self {
            http,
            target,
            version,
            lease: OnceCell::new(),
        };
        client.health().await?;
        client.ensure_lease().await?;
        Ok(client)
    }

    pub fn target(&self) -> &Target {
        &self.target
    }

    pub(crate) fn transport(&self, error: reqwest::Error) -> Error {
        let reason = if error.is_timeout() {
            "The gateway request timed out."
        } else if error.is_connect() {
            "The connection could not be established."
        } else {
            "Network I/O failed while contacting the gateway."
        };
        Error::Transport {
            endpoint: self.target.endpoint(),
            reason,
        }
    }

    pub(crate) fn request(&self, method: Method, path: &str) -> RequestBuilder {
        let mut req = self
            .http
            .request(method, format!("{}{path}", self.target.base_url()))
            .header("X-Vis-Protocol", PROTOCOL)
            .header("X-Vis-Min-Gateway-Protocol", MIN_GATEWAY_PROTOCOL)
            .header("X-Vis-Client", "vis-tui")
            .header("X-Vis-Client-Version", self.version);
        if let Some(secret) = &self.target.secret {
            req = req.bearer_auth(secret);
            let private = HeaderValue::from_str(secret).map(|mut header| {
                header.set_sensitive(true);
                header
            });
            // Pass an invalid header through reqwest's request error rather than
            // printing or silently dropping the credential.
            req = match private {
                Ok(header) => req.header("X-Vis-Gateway-Secret", header),
                Err(_) => req.header("X-Vis-Gateway-Secret", secret),
            };
        }
        if self.target.is_local() {
            req = req
                .header("X-Vis-Client-Pid", std::process::id())
                .header("Accept-Encoding", "identity");
        }
        if let Some(id) = self.lease.get() {
            req = req.header("X-Vis-Client-Id", id);
        }
        req
    }

    pub(crate) async fn send(&self, req: RequestBuilder) -> Result<Response, Error> {
        let response = req.send().await.map_err(|e| self.transport(e))?;
        let status = response.status();
        if status.is_success() {
            return Ok(response);
        }
        let body: serde_json::Value = response.json().await.unwrap_or_default();
        if body["error"]["type"] == "no-provider" {
            return Err(Error::NoProvider);
        }
        let reason = body["message"]
            .as_str()
            .or_else(|| body["error"]["message"].as_str());
        Err(Error::Http(reason.map(str::to_owned).unwrap_or_else(
            || format!("gateway HTTP {}", status.as_u16()),
        )))
    }

    pub(crate) async fn json<T: DeserializeOwned>(
        &self,
        req: RequestBuilder,
        wait: Duration,
    ) -> Result<T, Error> {
        self.send(req.header("Accept", "application/json").timeout(wait))
            .await?
            .json()
            .await
            .map_err(|e| {
                if e.is_decode() {
                    Error::Decode
                } else {
                    self.transport(e)
                }
            })
    }

    async fn health(&self) -> Result<Health, Error> {
        let response = self
            .send(
                self.request(Method::GET, "/healthz")
                    .header("Accept", "application/json")
                    .timeout(HEALTH_WAIT),
            )
            .await?;
        if response.status() != StatusCode::OK {
            return Err(Error::Unavailable);
        }
        let health: Health = response.json().await.map_err(|_| Error::Decode)?;
        if health.status != HEALTH_OK {
            return Err(Error::Unavailable);
        }
        if health.protocol.protocol < MIN_GATEWAY_PROTOCOL || PROTOCOL < health.protocol.min_client
        {
            return Err(Error::Protocol);
        }
        Ok(health)
    }

    pub(crate) async fn ensure_lease(&self) -> Result<&str, Error> {
        Ok(self
            .lease
            .get_or_try_init(|| async {
                let body = ClientLeaseRequest {
                    kind: Some("tui-client".into()),
                    pid: self
                        .target
                        .is_local()
                        .then(|| i64::from(std::process::id())),
                    name: None,
                };
                let lease: ClientLease = self
                    .json(
                        self.request(Method::POST, "/v1/clients").json(&body),
                        COLD_WAIT,
                    )
                    .await?;
                if lease.client_id.is_empty() {
                    return Err(Error::NoLease);
                }
                Ok(lease.client_id)
            })
            .await?)
    }

    pub async fn release(&self) -> Result<(), Error> {
        if let Some(id) = self.lease.get() {
            let path = format!("/v1/clients/{}", encoded(id));
            let _: ClientRelease = self
                .json(self.request(Method::DELETE, &path), READ_WAIT)
                .await?;
        }
        Ok(())
    }

    pub async fn sessions(&self, limit: u16, after: Option<&str>) -> Result<SessionList, Error> {
        let mut req = self
            .request(Method::GET, "/v1/sessions")
            .query(&[("limit", limit)]);
        if let Some(after) = after {
            req = req.query(&[("after", after)]);
        }
        self.json(req, READ_WAIT).await
    }

    pub async fn session(&self, id: &str) -> Result<Session, Error> {
        let path = format!("/v1/sessions/{}", encoded(id));
        self.json(self.request(Method::GET, &path), READ_WAIT).await
    }

    pub async fn session_seq(&self, id: &str) -> Result<SessionSeq, Error> {
        let path = format!("/v1/sessions/{}/seq", encoded(id));
        self.json(self.request(Method::GET, &path), READ_WAIT).await
    }

    pub async fn create_session(
        &self,
        body: &SessionCreateRequest,
    ) -> Result<SessionCreated, Error> {
        let req = self
            .request(Method::POST, "/v1/sessions?include=resume")
            .json(body);
        self.json(req, COLD_WAIT).await
    }

    /// The reference sends launch filters before the shared request type declares them.
    pub async fn create_session_with_launch(
        &self,
        body: &serde_json::Value,
    ) -> Result<SessionCreated, Error> {
        let req = self
            .request(Method::POST, "/v1/sessions?include=resume")
            .json(body);
        self.json(req, COLD_WAIT).await
    }

    pub async fn runtimes(&self) -> Result<RuntimeList, Error> {
        self.json(self.request(Method::GET, "/v1/runtimes"), READ_WAIT)
            .await
    }
}

pub(crate) fn encoded(value: &str) -> String {
    // These are path segments, not form values; a space must be %20, not +.
    let mut out = String::new();
    for &byte in value.as_bytes() {
        if byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'.' | b'_' | b'~') {
            out.push(char::from(byte));
        } else {
            use std::fmt::Write;
            write!(out, "%{byte:02X}").unwrap();
        }
    }
    out
}
