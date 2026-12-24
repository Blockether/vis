//! Native delivery over the provider HTTP port. No credential is logged.
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    path::PathBuf,
    sync::{Arc, Weak},
    time::Duration,
};
use vis_codec::lock::Lock;
use vis_contract::foreign;
use vis_gateway_core::{
    Gateway,
    devices::{Alert, AlertData, Device, PushSender, Verdict, usable_relay},
    services::ApiFuture,
};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{Headers, HttpPort, HttpRequest, Method};

mod alerts;
pub(crate) mod apns;
pub(crate) use alerts::on_event;
pub(crate) mod fcm;
mod mobile;
pub(crate) mod web;

pub const DEFAULT_RELAY: &str = "https://vis.relay.blockether.com";

/// The body of a push over the relay.
#[derive(Serialize)]
struct RelayPush<'a> {
    title: &'a str,
    body: &'a str,
    data: &'a AlertData,
    is_mutable: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    thread_id: Option<Cow<'a, str>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    collapse_id: Option<Cow<'a, str>>,
}

/// The answer of Apple or Google, or the error of the relay itself.
#[derive(Default, Deserialize)]
#[serde(default)]
struct RelayAnswer {
    #[serde(deserialize_with = "foreign::filled")]
    reason: Option<String>,
    #[serde(deserialize_with = "foreign::object")]
    error: RelayError,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct RelayError {
    #[serde(deserialize_with = "foreign::filled")]
    code: Option<String>,
}

pub struct NativePush {
    http: Arc<dyn HttpPort>,
    relay: Option<String>,
    state: Option<PathBuf>,
    direct: Option<NativeHttp>,
    fcm: mobile::Token,
    apns: mobile::Token,
}

impl std::fmt::Debug for NativePush {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("NativePush { .. }")
    }
}

impl NativePush {
    pub fn new(http: Arc<dyn HttpPort>, relay: Option<String>) -> Self {
        Self {
            http,
            relay: relay.and_then(|s| usable_relay(&s).map(str::to_owned)),
            state: None,
            direct: None,
            fcm: mobile::Token::default(),
            apns: mobile::Token::default(),
        }
    }

    pub(crate) fn with_state(http: NativeHttp, state: PathBuf) -> Self {
        Self {
            http: Arc::new(http.clone()),
            relay: None,
            state: Some(state),
            direct: Some(http),
            fcm: mobile::Token::default(),
            apns: mobile::Token::default(),
        }
    }

    async fn relay(&self, url: &str, grant: &str, alert: &Alert) -> Verdict {
        let payload = json!(RelayPush {
            title: &alert.title,
            body: &alert.body,
            data: &alert.data,
            is_mutable: true,
            thread_id: alert.thread_id(),
            collapse_id: alert.collapse_id(),
        });
        let headers = Headers::from([
            ("authorization".into(), format!("Bearer {grant}")),
            ("content-type".into(), "application/json".into()),
        ]);
        let request = HttpRequest {
            method: Method::Post,
            url: format!("{url}{}", vis_gateway_core::relay::PUSH),
            headers,
            body: payload.to_string().into_bytes(),
        };
        let first = self.post(request.clone(), grant).await;
        if matches!(first.status, 0 | 502 | 503 | 504) {
            tokio::time::sleep(Duration::from_millis(300)).await;
            return self.post(request, grant).await;
        }
        first
    }

    async fn post(&self, req: HttpRequest, grant: &str) -> Verdict {
        let Some((status, answer)) = mobile::request::<RelayAnswer>(&*self.http, req).await else {
            return failed("transport-error");
        };
        // A relay response is not trusted to echo a grant or arbitrary text.
        let reason = answer.reason.or(answer.error.code).unwrap_or_default();
        let reason = if reason.len() <= 96
            && !reason.contains(grant)
            && reason
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"-_".contains(&b))
        {
            reason
        } else {
            "relay-error".into()
        };
        Verdict {
            status,
            reason,
            evict: matches!(status, 404 | 410),
            environment: None,
        }
    }
}

fn failed(reason: &str) -> Verdict {
    Verdict {
        reason: reason.into(),
        ..Verdict::default()
    }
}

impl PushSender for NativePush {
    fn send(&self, device: Device, alert: Alert) -> ApiFuture<'_, Verdict> {
        Box::pin(async move {
            let configured;
            let mut relay = device
                .relay_url
                .as_deref()
                .and_then(usable_relay)
                .or(self.relay.as_deref());
            if device.grant.is_some()
                && relay.is_none()
                && let Some(state) = &self.state
            {
                configured = crate::store::devices::relay_settings(state).0;
                relay = usable_relay(&configured);
            }
            if let (Some(grant), Some(url)) = (device.grant.as_deref(), relay) {
                return Ok(self.relay(url, grant, &alert).await);
            }
            if device.platform == "web"
                && let (Some(http), Some(state)) = (&self.direct, &self.state)
            {
                return Ok(web::send(
                    http,
                    state,
                    device.token.as_deref().unwrap_or_default(),
                    &alert,
                )
                .await);
            }
            if device.platform == "android"
                && let (Some(state), Some(token)) = (&self.state, device.token.as_deref())
            {
                return Ok(fcm::send(&*self.http, state, &self.fcm, token, &alert).await);
            }
            if matches!(device.platform.as_str(), "ios" | "ipados")
                && device.token.is_some()
                && let (Some(http), Some(state)) = (&self.direct, &self.state)
            {
                return Ok(apns::send(http, state, &self.apns, &device, &alert).await);
            }
            Ok(device.unavailable())
        })
    }
}

/// The host can share this HTTP port with the native push sender and the model client.
pub struct NativeCallbacks {
    http: Arc<dyn HttpPort>,
    gateway: Lock<Weak<Gateway>>,
}

impl NativeCallbacks {
    pub fn new(http: Arc<dyn HttpPort>) -> Self {
        Self {
            http,
            gateway: Lock::default(),
        }
    }

    pub(crate) fn attach(&self, gateway: &Arc<Gateway>) {
        self.gateway.replace(Arc::downgrade(gateway));
    }
}

impl std::fmt::Debug for NativeCallbacks {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("NativeCallbacks { .. }")
    }
}

impl vis_gateway_core::automation::AutomationIo for NativeCallbacks {
    fn signal(&self, topic: &str, payload: Value) {
        if let Some(gateway) = self.gateway.lock().upgrade() {
            gateway.publish_automation_signal(topic, payload);
        }
    }

    fn callback(
        &self,
        url: String,
        id: String,
        timestamp: String,
        signature: Option<String>,
        payload: String,
    ) -> ApiFuture<'_, Option<u16>> {
        Box::pin(async move {
            let mut headers = Headers::from([
                ("content-type".into(), "application/json".into()),
                ("user-agent".into(), "Vis-Automations".into()),
                ("webhook-id".into(), id),
                ("webhook-timestamp".into(), timestamp),
            ]);
            if let Some(s) = signature {
                headers.insert("webhook-signature".into(), s);
            }
            let request = HttpRequest {
                method: Method::Post,
                url,
                headers,
                body: payload.into_bytes(),
            };
            Ok(
                tokio::time::timeout(Duration::from_secs(10), self.http.send(request))
                    .await
                    .ok()
                    .and_then(Result::ok)
                    .map(|response| response.status),
            )
        })
    }
}

#[cfg(all(test, feature = "turn-fixture"))]
mod tests {
    use super::*;
    use http_body_util::{BodyExt, Full};
    use hyper::{
        body::{Bytes, Incoming},
        server::conn::http1,
        service::service_fn,
    };
    use hyper_util::rt::TokioIo;
    use std::{
        convert::Infallible,
        sync::{
            Arc,
            atomic::{AtomicUsize, Ordering},
        },
    };

    #[tokio::test]
    async fn relay_retries_transient_status_and_never_echoes_the_grant() {
        let server = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("http://{}", server.local_addr().unwrap());
        let count = Arc::new(AtomicUsize::new(0));
        let seen = count.clone();
        let worker = tokio::spawn(async move {
            while let Ok((socket, _)) = server.accept().await {
                let seen = seen.clone();
                let handler = service_fn(move |request: hyper::Request<Incoming>| {
                    let n = seen.fetch_add(1, Ordering::SeqCst);
                    async move {
                        assert_eq!(request.uri().path(), "/v1/push");
                        assert_eq!(request.headers()["authorization"], "Bearer fixture-secret");
                        assert_eq!(request.headers()["content-type"], "application/json");
                        let bytes = request.into_body().collect().await.unwrap().to_bytes();
                        let body: Value = serde_json::from_slice(&bytes).unwrap();
                        assert_eq!(
                            body,
                            json!({"title":"Vis","body":"test","data":{"type":"test"},"is_mutable":true})
                        );
                        Ok::<_, Infallible>(
                            hyper::Response::builder()
                                .status(if n == 0 { 503 } else { 410 })
                                .body(Full::new(Bytes::from_static(
                                    br#"{"reason":"fixture-secret"}"#,
                                )))
                                .unwrap(),
                        )
                    }
                });
                // The native client can reconnect for its retry.
                let _ = http1::Builder::new()
                    .keep_alive(false)
                    .serve_connection(TokioIo::new(socket), handler)
                    .await;
            }
        });
        let sender = NativePush::new(Arc::new(vis_llm::native::NativeHttp::default()), Some(url));
        let verdict = sender
            .send(
                Device {
                    grant: Some("fixture-secret".into()),
                    ..Default::default()
                },
                Alert {
                    title: "Vis".into(),
                    body: "test".into(),
                    data: vis_gateway_core::devices::AlertData::Test,
                },
            )
            .await
            .unwrap();
        worker.abort();
        assert_eq!(count.load(Ordering::SeqCst), 2);
        assert_eq!(verdict.status, 410);
        assert!(verdict.evict);
        assert_eq!(verdict.reason, "relay-error");
    }
}
