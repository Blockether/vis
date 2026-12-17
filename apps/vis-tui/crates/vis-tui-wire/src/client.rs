mod media;

pub use media::Attachment;

use crate::{model::*, target::Target};
use reqwest::{
    Method, RequestBuilder, Response, StatusCode, Url,
    header::{self, HeaderValue},
};
use serde::de::DeserializeOwned;
use serde_json::Value;
use std::{collections::HashMap, sync::Mutex, time::Duration};
use tokio::sync::OnceCell;

const ETAG_CACHE_LIMIT: usize = 64;

const HEALTH_WAIT: Duration = Duration::from_secs(3);
pub(crate) const READ_WAIT: Duration = Duration::from_secs(30);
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
    #[error("could not read certificates from {0}")]
    InvalidCa(&'static str),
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
    #[error("{message}")]
    Status {
        status: StatusCode,
        code: Option<String>,
        message: String,
    },
    #[error("invalid gateway JSON response")]
    Decode,
}

impl Error {
    /// The gateway does not serve this route yet (501).
    pub fn is_not_implemented(&self) -> bool {
        matches!(self, Self::Status { status, .. } if *status == StatusCode::NOT_IMPLEMENTED)
    }
}

pub struct Client {
    http: reqwest::Client,
    target: Target,
    version: &'static str,
    lease: Mutex<Option<String>>,
    lease_registration: tokio::sync::Mutex<()>,
    etags: Mutex<HashMap<Url, (HeaderValue, Value)>>,
    capabilities: OnceCell<Value>,
    unanswered_creates: Mutex<HashMap<String, String>>,
}

impl Client {
    pub async fn connect(target: Target, version: &'static str) -> Result<Self, Error> {
        let mut headers = header::HeaderMap::new();
        headers.insert(header::ACCEPT, HeaderValue::from_static("application/json"));
        let mut http = reqwest::Client::builder()
            .default_headers(headers)
            .connect_timeout(Duration::from_secs(2))
            .redirect(reqwest::redirect::Policy::none());
        if target.base_url().starts_with("https://") {
            // Keep the system roots. These PEM files can add private roots.
            let mut loaded = Vec::new();
            for name in ["VIS_CA_CERT", "VIS_SYSTEM_CA_CERT", "SSL_CERT_FILE"] {
                let Some(path) = std::env::var_os(name).filter(|path| !path.is_empty()) else {
                    continue;
                };
                if loaded.contains(&path) {
                    continue;
                }
                let pem = std::fs::read(&path).map_err(|_| Error::InvalidCa(name))?;
                let roots = reqwest::Certificate::from_pem_bundle(&pem)
                    .map_err(|_| Error::InvalidCa(name))?;
                if roots.is_empty() {
                    return Err(Error::InvalidCa(name));
                }
                http = http.tls_certs_merge(roots);
                loaded.push(path);
            }
        }
        let http = http.build().map_err(|_| Error::Unavailable)?;
        let client = Self {
            http,
            target,
            version,
            lease: Mutex::default(),
            lease_registration: tokio::sync::Mutex::default(),
            etags: Mutex::default(),
            capabilities: OnceCell::new(),
            unanswered_creates: Mutex::default(),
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
        if let Some(id) = self.lease.lock().unwrap().as_ref() {
            req = req.header("X-Vis-Client-Id", id);
        }
        req
    }

    pub(crate) async fn raw(&self, req: RequestBuilder) -> Result<Response, Error> {
        req.send().await.map_err(|e| self.transport(e))
    }

    pub(crate) async fn send(&self, req: RequestBuilder) -> Result<Response, Error> {
        let response = self.raw(req).await?;
        self.checked(response).await
    }

    pub(crate) async fn checked(&self, response: Response) -> Result<Response, Error> {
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
        Err(Error::Status {
            status,
            code: body["error"]["type"].as_str().map(str::to_owned),
            message: reason
                .map(str::to_owned)
                .unwrap_or_else(|| format!("gateway HTTP {}", status.as_u16())),
        })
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

    pub(crate) async fn revalidated_json<T: DeserializeOwned>(
        &self,
        req: RequestBuilder,
        wait: Duration,
    ) -> Result<T, Error> {
        let mut request = req.timeout(wait).build().map_err(|e| self.transport(e))?;
        let key = request.url().clone();
        let previous = self.etags.lock().unwrap().get(&key).cloned();
        if let Some((tag, _)) = &previous {
            request
                .headers_mut()
                .insert(header::IF_NONE_MATCH, tag.clone());
        }
        let response = self
            .http
            .execute(request)
            .await
            .map_err(|e| self.transport(e))?;
        let body = if response.status() == StatusCode::NOT_MODIFIED {
            previous.map(|(_, body)| body).ok_or(Error::Decode)?
        } else {
            let response = self.checked(response).await?;
            let tag = response.headers().get(header::ETAG).cloned();
            let body: Value = response.json().await.map_err(|e| {
                if e.is_decode() {
                    Error::Decode
                } else {
                    self.transport(e)
                }
            })?;
            let mut cache = self.etags.lock().unwrap();
            if let Some(tag) = tag {
                if cache.len() >= ETAG_CACHE_LIMIT {
                    cache.clear();
                }
                cache.insert(key, (tag, body.clone()));
            } else {
                cache.remove(&key);
            }
            body
        };
        serde_json::from_value(body).map_err(|_| Error::Decode)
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

    pub(crate) async fn ensure_lease(&self) -> Result<(), Error> {
        let _registration = self.lease_registration.lock().await;
        if self.lease.lock().unwrap().is_some() {
            return Ok(());
        }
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
        *self.lease.lock().unwrap() = Some(lease.client_id);
        Ok(())
    }

    pub(crate) fn forget_unknown_lease(&self, response: &Response) -> bool {
        let Some(rejected) = response
            .headers()
            .get(UNKNOWN_LEASE_HEADER)
            .and_then(|header| header.to_str().ok())
        else {
            return false;
        };
        let mut lease = self.lease.lock().unwrap();
        if lease.as_deref() == Some(rejected) {
            *lease = None;
        }
        true
    }

    pub async fn release(&self) -> Result<(), Error> {
        let lease = self.lease.lock().unwrap().clone();
        if let Some(id) = lease {
            let path = format!("/v1/clients/{}", encoded(&id));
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
        self.revalidated_json(req, READ_WAIT).await
    }

    pub async fn session(&self, id: &str) -> Result<Session, Error> {
        let path = format!("/v1/sessions/{}", encoded(id));
        self.json(self.request(Method::GET, &path), READ_WAIT).await
    }

    pub async fn create_session(
        &self,
        body: &SessionCreateRequest,
    ) -> Result<SessionCreatedMinimal, Error> {
        serde_json::from_value(self.create_session_resuming(body).await?).map_err(|_| Error::Decode)
    }

    /// Create a session and read its attach baseline in the same request.
    pub async fn create_session_resuming(
        &self,
        body: &SessionCreateRequest,
    ) -> Result<Value, Error> {
        let mut body = body.clone();
        let proposed = body.idempotency_key.take();
        let options = serde_json::to_string(&body).map_err(|_| Error::Decode)?;
        let held = self
            .unanswered_creates
            .lock()
            .map_err(|_| Error::Decode)?
            .remove(&options);
        body.idempotency_key = held.or(proposed);
        let req = crate::session_state::session_snapshot_query(
            self.request(Method::POST, "/v1/sessions"),
        )
        .json(&body);
        let result = self.json(req, COLD_WAIT).await;
        if result.is_err()
            && let Some(key) = body.idempotency_key
            && let Ok(mut unanswered) = self.unanswered_creates.lock()
        {
            unanswered.insert(options, key);
        }
        result
    }

    pub async fn capabilities(&self) -> Result<Value, Error> {
        self.capabilities
            .get_or_try_init(|| self.json(self.request(Method::GET, "/v1/capabilities"), READ_WAIT))
            .await
            .cloned()
    }

    pub async fn runtimes(&self) -> Result<RuntimeList, Error> {
        match self
            .json::<RuntimeList>(self.request(Method::GET, "/v1/runtimes"), READ_WAIT)
            .await
        {
            Ok(mut catalog) => {
                catalog.runtimes.retain(|runtime| runtime.available);
                Ok(catalog)
            }
            Err(Error::Status {
                status: StatusCode::NOT_FOUND,
                ..
            }) => Ok(RuntimeList { runtimes: vec![] }),
            Err(error) => Err(error),
        }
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
