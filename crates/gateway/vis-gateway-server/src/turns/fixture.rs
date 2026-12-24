//! Test-only Chat adapter. It can only connect to a loopback fixture.
use super::{Execution, Factories, Gateway, Turn};
use serde_json::json;
use std::{
    collections::VecDeque,
    io,
    net::IpAddr,
    pin::Pin,
    sync::{Arc, Weak},
    task::{Context, Poll},
};
use vis_codec::lock::Lock;
use vis_engine::{
    driver::{CallRequest, Invocation, Provider, ProviderFrame, ProviderStream, Tools},
    transcript::ToolResult,
};
use vis_gateway_core::{ApiError, store::SessionFacts};
use vis_llm::native::NativeHttp;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Route, StreamEvent, StreamFailure, ToolDefinition},
    codec::{ProviderFacts, StreamCodec, chat},
    ports::{BoxFuture, HttpPort, HttpResponse},
    sse::Reader,
};

pub(crate) struct FixtureRouting;
impl vis_gateway_core::services::Routing for FixtureRouting {
    fn validate_pin(
        &self,
        pin: vis_gateway_core::store::ModelPin,
    ) -> vis_gateway_core::services::ApiFuture<'_, vis_gateway_core::store::ModelPin> {
        Box::pin(async move {
            if pin.provider == "script" && pin.model == "script-chat" {
                Ok(pin)
            } else {
                Err(ApiError::new(
                    400,
                    "unknown-model",
                    "Unknown fixture model.",
                ))
            }
        })
    }

    fn default_model(
        &self,
    ) -> vis_gateway_core::services::ApiFuture<'_, vis_gateway_core::store::ModelPin> {
        Box::pin(async {
            Ok(vis_gateway_core::store::ModelPin {
                provider: "script".into(),
                model: "script-chat".into(),
            })
        })
    }
}

pub(crate) fn from_env(host: &str) -> io::Result<Option<Arc<dyn Factories>>> {
    let Some(port) = std::env::var_os("VIS_TEST_PROVIDER_PORT") else {
        return Ok(None);
    };
    let invalid =
        || io::Error::other("The test provider requires a loopback gateway and a valid port.");
    if !host.parse::<IpAddr>().is_ok_and(|ip| ip.is_loopback()) {
        return Err(invalid());
    }
    let port = port
        .to_str()
        .and_then(|p| p.parse::<u16>().ok())
        .filter(|p| *p > 0 && *p != 7890)
        .ok_or_else(invalid)?;
    let fallback = Arc::new(FixtureTools::default());
    Ok(Some(Arc::new(Fixture(
        Arc::new(Chat {
            http: NativeHttp::default(),
            facts: ProviderFacts {
                provider: "script".into(),
                base_url: format!("http://127.0.0.1:{port}/v1"),
                ..Default::default()
            },
        }),
        fallback,
    ))))
}
struct Fixture(Arc<Chat>, Arc<FixtureTools>);
impl Factories for Fixture {
    fn attach(&self, gateway: &Arc<Gateway>) {
        self.1.gateway.replace(Arc::downgrade(gateway));
    }

    fn build<'a>(
        &'a self,
        _: &'a SessionFacts,
        _: &'a Turn,
        _: vis_llm::cache_warmer::CacheWarmer,
    ) -> vis_gateway_core::services::ApiFuture<'a, Execution> {
        Box::pin(async move {
            let route = Route {
                provider: "script".into(),
                model: "script-chat".into(),
            };
            Ok(Execution {
                extension_command: None,
                accepts_audio: Box::new(|_| false),
                provider: self.0.clone(),
                tools: self.1.clone(),
                route: Some(route.clone()),
                source_key: "code".into(),
                language: Some("python".into()),
                runtime_prompt: None,
                limits: vis_engine::limits::TurnLimits::default(),
                request: CanonicalRequest {
                    model: route.model,
                    tools: vec![ToolDefinition {
                        name: "py3".into(),
                        description: None,
                        schema: json!({"type":"object","properties":{"code":{"type":"string"}},"required":["code"]}),
                    }],
                    ..Default::default()
                },
            })
        })
    }
}
/// Wait up to 8 s for a fixture Task, the way a session block awaits it.
async fn await_task(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    id: &str,
) -> Result<serde_json::Value, vis_gateway_core::ApiError> {
    let wait = async {
        loop {
            let seen = gw.team().generation();
            let outcome = vis_gateway_core::agents::guest_task(
                gw,
                sid,
                activation,
                id,
                vis_gateway_core::agents::GuestTask::Await,
            )
            .await?;
            if outcome.state != vis_gateway_core::agents::GuestState::Running {
                return Ok(serde_json::json!(outcome));
            }
            let recheck = std::time::Duration::from_secs(1);
            let _ = tokio::time::timeout(recheck, gw.team().woken(seen)).await;
        }
    };
    tokio::time::timeout(std::time::Duration::from_secs(8), wait)
        .await
        .unwrap_or(Ok(serde_json::Value::Null))
}

#[derive(Default)]
struct FixtureTools {
    gateway: Lock<Weak<Gateway>>,
}
impl Tools for FixtureTools {
    fn run(&self, call: Invocation) -> BoxFuture<'_, ToolResult> {
        Box::pin(async move {
            let gateway = self.gateway.lock().upgrade();
            // Interpret only fixture data. Never run source code here.
            if let Some(script) = call.source.strip_prefix("fixture council ")
                && let Some(gw) = gateway
                && let Ok(request) = serde_json::from_str::<serde_json::Value>(script)
            {
                let (sid, activation) = (&call.run.session_id, &call.run.turn_id);
                let result = match request["call"].as_str().unwrap_or_default() {
                    "task.wait" => {
                        let id = request["args"]["task_id"].as_str().unwrap_or_default();
                        await_task(&gw, sid, activation, id).await
                    }
                    name => {
                        vis_gateway_core::agents::host_call(
                            &gw,
                            sid,
                            activation,
                            name,
                            request["args"].clone(),
                        )
                        .await
                    }
                };
                return match result {
                    Ok(value) => ToolResult {
                        stdout: Some(value.to_string()),
                        ..Default::default()
                    },
                    Err(error) => ToolResult {
                        error: Some(format!("{error:?}")),
                        ..Default::default()
                    },
                };
            }
            if call.source.trim() == "print(6 * 7)" {
                ToolResult {
                    stdout: Some("42\n".into()),
                    ..Default::default()
                }
            } else {
                ToolResult {
                    error: Some("The fixture cannot run this source.".into()),
                    ..Default::default()
                }
            }
        })
    }
}
struct Chat {
    http: NativeHttp,
    facts: ProviderFacts,
}
impl Provider for Chat {
    fn request(
        &self,
        call: CallRequest,
    ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        Box::pin(async move {
            let request = chat::build_request(&call.request, &self.facts);
            let response = self
                .http
                .send(request)
                .await
                .map_err(|_| failure("The test provider is unavailable."))?;
            if response.status != 200 {
                return Err(failure("The test provider did not return 200."));
            }
            let mut codec = chat::Stream::new(&call.request, &self.facts);
            codec.set_http_facts(response.status, &response.headers);
            Ok(Box::pin(Frames {
                response,
                codec,
                reader: Reader::default(),
                pending: VecDeque::new(),
                ended: false,
            }) as Pin<Box<dyn ProviderStream>>)
        })
    }
}
fn failure(message: &str) -> StreamFailure {
    StreamFailure {
        code: None,
        message: message.into(),
        status: None,
        reached_output: false,
    }
}
struct Frames {
    response: HttpResponse,
    codec: chat::Stream,
    reader: Reader,
    pending: VecDeque<ProviderFrame>,
    ended: bool,
}
impl Drop for Frames {
    fn drop(&mut self) {
        self.response.abort.abort();
    }
}
impl ProviderStream for Frames {
    fn poll_frame(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        let this = self.get_mut();
        loop {
            if let Some(frame) = this.pending.pop_front() {
                return Poll::Ready(Some(frame));
            }
            if this.ended {
                return Poll::Ready(None);
            }
            match this.response.chunks.as_mut().poll_chunk(cx) {
                Poll::Pending => return Poll::Pending,
                Poll::Ready(Some(Ok(bytes))) => {
                    let mut events = Vec::new();
                    let result = this.reader.feed(&bytes, |event| {
                        events.extend(this.codec.feed(event)?);
                        Ok(())
                    });
                    let failed = events
                        .iter()
                        .any(|e| matches!(e, StreamEvent::Error { .. }));
                    this.pending
                        .extend(events.into_iter().map(ProviderFrame::Event));
                    if result.is_err() {
                        this.pending.push_back(ProviderFrame::Failure(failure(
                            "Invalid test provider stream.",
                        )));
                        this.ended = true;
                    } else if failed {
                        this.ended = true;
                    } else if this.reader.saw_done() {
                        this.pending
                            .push_back(ProviderFrame::Reply(Box::new(this.codec.response())));
                        this.ended = true;
                    }
                }
                Poll::Ready(_) => {
                    this.pending
                        .extend(this.codec.eof().into_iter().map(ProviderFrame::Event));
                    this.ended = true;
                }
            }
        }
    }
}
