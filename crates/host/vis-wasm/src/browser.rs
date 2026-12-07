use crate::{
    events::BrowserEvents,
    memory::MemoryStore,
    ports::{BrowserClock, BrowserRandom, BrowserSpawner},
    sqlite::SqliteStore,
    stream::BrowserStream,
    virtual_workspace::{BrowserFiles, BrowserSite, VirtualWorkspace},
};
use js_sys::{Function, Promise, Uint8Array};
use std::rc::Rc;
use vis_core::{
    ApiError, Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    services::{ApiFuture, OpenApiAsset, Services},
};
use wasm_bindgen::{JsCast, prelude::*};
use wasm_bindgen_futures::JsFuture;

// The core permits 64 Mi UTF-16 code units for JSON. UTF-8 needs at most
// three bytes per unit. The core applies its own limit after gzip decoding.
const BODY_LIMIT: u32 = 3 * 64 * 1024 * 1024;

#[wasm_bindgen]
pub struct BrowserConfig {
    core: Config,
    openapi: Option<Function>,
    manual: Option<Function>,
    #[cfg(feature = "full")]
    inference: Option<Function>,
    #[cfg(all(feature = "full", feature = "browser-turns"))]
    voice_owner: bool,
    #[cfg(feature = "browser-turns")]
    provider: Option<crate::turns::ProviderConfig>,
    #[cfg(feature = "browser-turns")]
    relay: String,
    #[cfg(feature = "browser-turns")]
    turn_lifetime: Option<Function>,
    #[cfg(feature = "browser-turns")]
    runtime: Option<crate::turns::runtime::Config>,
    #[cfg(feature = "browser-turns")]
    remote_workspace: Option<crate::turns::Broker>,
    #[cfg(feature = "browser-turns")]
    prompt_assets: Option<Function>,
}

impl std::fmt::Debug for BrowserConfig {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("BrowserConfig").finish_non_exhaustive()
    }
}

#[derive(Debug)]
struct BrowserOpenApi(Function);

impl OpenApiAsset for BrowserOpenApi {
    fn load(&self, etag: &str, size: usize) -> ApiFuture<'_, Vec<u8>> {
        let size = size as u32;
        let pending = self
            .0
            .call2(&JsValue::UNDEFINED, &etag.into(), &size.into());
        Box::pin(async move {
            let unavailable = |_| {
                ApiError::new(
                    503,
                    "openapi-unavailable",
                    "The OpenAPI asset is not available.",
                )
            };
            let value = JsFuture::from(Promise::resolve(&pending.map_err(unavailable)?))
                .await
                .map_err(unavailable)?;
            let bytes = value.dyn_into::<Uint8Array>().map_err(unavailable)?;
            if bytes.length() != size {
                return Err(unavailable(JsValue::UNDEFINED));
            }
            Ok(bytes.to_vec())
        })
    }
}

#[wasm_bindgen]
impl BrowserConfig {
    #[wasm_bindgen(constructor)]
    pub fn new(token: String, host: String, port: u16) -> Result<BrowserConfig, JsError> {
        if token.is_empty() {
            return Err(JsError::new("The browser gateway needs a token."));
        }
        Ok(Self {
            core: Config {
                token,
                host,
                port,
                force_token: true,
                ..Config::default()
            },
            openapi: None,
            manual: None,
            #[cfg(feature = "full")]
            inference: None,
            #[cfg(all(feature = "full", feature = "browser-turns"))]
            voice_owner: false,
            #[cfg(feature = "browser-turns")]
            provider: None,
            #[cfg(feature = "browser-turns")]
            relay: String::new(),
            #[cfg(feature = "browser-turns")]
            turn_lifetime: None,
            #[cfg(feature = "browser-turns")]
            runtime: None,
            #[cfg(feature = "browser-turns")]
            remote_workspace: None,
            #[cfg(feature = "browser-turns")]
            prompt_assets: None,
        })
    }

    /// Load one pinned manual asset by its checked relative path.
    pub fn set_manual_loader(&mut self, loader: Function) {
        self.manual = Some(loader);
    }

    /// The callback resolves to the generated gzip asset. The core checks its length and ETag.
    pub fn set_openapi_loader(&mut self, loader: Function) {
        self.openapi = Some(loader);
    }

    /// Use the full browser host inference transport.
    #[cfg(feature = "full")]
    pub fn set_inference(&mut self, call: Function) {
        self.inference = Some(call);
    }

    /// The host transport enforces a fixed same-origin relay path.
    #[cfg(feature = "browser-turns")]
    pub fn set_provider_relay(&mut self, url: String) {
        self.relay = url;
    }

    /// Attach the same-origin broker transport for sign-in and remote services.
    #[cfg(feature = "browser-turns")]
    pub fn set_broker(&mut self, call: Function) {
        if let Some(provider) = &mut self.provider {
            provider.broker = Some(crate::turns::Broker(call));
        }
    }

    /// Allow Council callbacks from the selected runtime, not from other peers.
    #[cfg(feature = "browser-turns")]
    pub fn enable_runtime_council(&mut self) {
        if let Some(runtime) = &mut self.runtime {
            runtime.council = runtime.open.is_some();
        }
    }

    /// Allow read-only workspace calls through the selected broker.
    #[cfg(feature = "browser-turns")]
    pub fn set_remote_workspace(&mut self, call: Function) {
        self.remote_workspace = Some(crate::turns::Broker(call));
    }

    /// Resolve pinned local tokenizer bytes only when a client inspects the prompt.
    #[cfg(feature = "browser-turns")]
    pub fn set_prompt_tokenizer(&mut self, assets: Function) {
        self.prompt_assets = Some(assets);
    }

    /// Keep a Service Worker request alive while a turn is running.
    #[cfg(feature = "browser-turns")]
    pub fn set_turn_lifetime(&mut self, hold: Function) {
        self.turn_lifetime = Some(hold);
    }

    /// Set the descriptor tool and optional WebSocket lease for remote evaluation.
    #[cfg(feature = "browser-turns")]
    pub fn set_runtime_tool(
        &mut self,
        tool: &str,
        lease: Option<Function>,
        language: Option<String>,
    ) -> Result<(), JsError> {
        self.runtime = Some(crate::turns::runtime::Config::new(tool, lease, language)?);
        Ok(())
    }

    /// Attach the session profile reviewed and opened by the browser package host.
    #[cfg(feature = "browser-turns")]
    pub fn set_runtime_package(
        &mut self,
        manifest: &[u8],
        digest: String,
        lease: Function,
    ) -> Result<(), JsError> {
        self.runtime = Some(crate::turns::runtime::Config::from_package(
            manifest, digest, lease,
        )?);
        Ok(())
    }

    /// Set one browser provider before starting the gateway.
    #[cfg(feature = "browser-turns")]
    pub fn set_provider(
        &mut self,
        options: &str,
        credential: String,
        callback: Function,
    ) -> Result<(), JsError> {
        let options: serde_json::Value = serde_json::from_str(options)
            .map_err(|_| JsError::new("Invalid browser provider options."))?;
        let read = |key| options[key].as_str().map(str::to_owned);
        self.provider = Some(crate::turns::ProviderConfig {
            id: read("id").unwrap_or_default(),
            endpoint: read("endpoint").unwrap_or_default(),
            model: read("model").unwrap_or_default(),
            style: read("style").unwrap_or_default(),
            project: read("project"),
            pricing: options["pricing"].clone(),
            input_limit: options["input_limit"].as_i64().filter(|n| *n > 0),
            resume_scope: read("resume_scope"),
            extensions: options["extensions"] == true,
            metadata: options["metadata"] == true,
            credential,
            callback,
            broker: None,
            tokenizer: None,
        });
        Ok(())
    }

    #[wasm_bindgen(setter)]
    pub fn set_require_token(&mut self, value: bool) {
        self.core.force_token = value;
    }

    #[wasm_bindgen(setter)]
    pub fn set_db(&mut self, value: String) {
        self.core.db = Some(value);
    }

    #[wasm_bindgen(setter)]
    pub fn set_pid(&mut self, value: u32) {
        self.core.pid = Some(value);
    }

    pub fn set_engine(&mut self, version: String, build: String) {
        self.core.version = Some(version);
        self.core.build = Some(build);
    }

    #[wasm_bindgen(setter)]
    pub fn set_addresses(&mut self, addresses: Vec<String>) {
        self.core.addresses = addresses;
    }
}

/// Read the manifest at the package byte boundary. This does not open a lease.
#[cfg(feature = "browser-turns")]
#[wasm_bindgen]
pub fn browser_runtime_manifest(bytes: &[u8]) -> Result<String, JsError> {
    let descriptor = crate::turns::runtime::browser_descriptor(bytes)?;
    serde_json::to_string(&descriptor).map_err(|_| JsError::new("Invalid runtime descriptor."))
}

/// One gateway per Service Worker generation. This does not grant loopback or stdio trust.
#[cfg(feature = "browser-turns")]
type GatewayCore = Rc<Gateway>;
#[cfg(not(feature = "browser-turns"))]
type GatewayCore = Gateway;

#[derive(Debug)]
#[wasm_bindgen]
pub struct BrowserGateway(
    GatewayCore,
    std::cell::RefCell<Option<vis_core::automation::Scheduler>>,
    Option<SqliteStore>,
    #[cfg(all(feature = "full", feature = "browser-turns"))] Option<Rc<crate::voice::BrowserVoice>>,
);

#[wasm_bindgen]
impl BrowserGateway {
    #[wasm_bindgen(constructor)]
    pub fn new(
        mut config: BrowserConfig,
        store_call: Option<Function>,
    ) -> Result<BrowserGateway, JsError> {
        let _ = &mut config;
        #[cfg(feature = "browser-turns")]
        let mut link = None;
        let store = store_call.map(SqliteStore::new);
        let services = match store.clone() {
            Some(sqlite) => {
                let events = Rc::new(BrowserEvents::new(sqlite.clone()));
                #[cfg(feature = "browser-turns")]
                let credentials = config
                    .provider
                    .as_ref()
                    .map(|p| p.credential.clone())
                    .into_iter()
                    .collect();
                #[cfg(not(feature = "browser-turns"))]
                let credentials = Vec::new();
                #[cfg(feature = "browser-turns")]
                let remote = config.remote_workspace.take();
                #[cfg(feature = "browser-turns")]
                let tokenizer = config
                    .prompt_assets
                    .take()
                    .map(crate::turns::prompt::tokenizer_loader);
                let mut services = Services {
                    configuration: crate::config::configuration(sqlite.clone()),
                    providers: Rc::new(crate::provider_routes::Registry),
                    store: Rc::new(sqlite.clone()),
                    sessions: Rc::new(VirtualWorkspace {
                        #[cfg(feature = "browser-turns")]
                        runtime: config.runtime.clone(),
                        #[cfg(feature = "browser-turns")]
                        remote: remote.clone(),
                        #[cfg(feature = "browser-turns")]
                        prompt: tokenizer.clone().zip(config.provider.as_ref()).map(
                            |(assets, p)| {
                                let route = vis_providers::canonical::Route {
                                    provider: p.id.clone(),
                                    model: p.model.clone(),
                                };
                                crate::turns::prompt::Inspector::new(sqlite.clone(), route, assets)
                            },
                        ),
                    }),
                    files: Rc::new(BrowserFiles {
                        store: sqlite.clone(),
                        #[cfg(feature = "browser-turns")]
                        remote,
                    }),
                    site: Some(Rc::new(BrowserSite {
                        store: Some(sqlite.clone()),
                        manual: config.manual.take(),
                    })),
                    devices: Some(Rc::new(crate::devices::MachineOrder(sqlite.clone()))),
                    turns: Rc::new(crate::sdk::SdkState(sqlite.clone())),
                    events: events.clone(),
                    snapshots: Some(Rc::new(crate::sqlite::snapshot::Export(
                        sqlite.clone(),
                        credentials,
                    ))),
                    ..Services::default()
                };
                let _ = &mut services;
                #[cfg(feature = "browser-turns")]
                if let Some(mut provider) = config.provider.take() {
                    provider.tokenizer = tokenizer;
                    link = Some(crate::turns::attach(
                        &mut services,
                        sqlite,
                        events,
                        provider,
                        &config.relay,
                        config.turn_lifetime.take(),
                        config.runtime.take(),
                    )?);
                }
                services
            }
            None => Services {
                store: Rc::new(MemoryStore::default()),
                site: config.manual.take().map(|manual| {
                    Rc::new(BrowserSite {
                        store: None,
                        manual: Some(manual),
                    }) as Rc<dyn vis_core::services::SiteHost>
                }),
                providers: Rc::new(crate::provider_routes::Registry),
                ..Services::default()
            },
        };
        #[cfg(all(feature = "full", feature = "browser-turns"))]
        {
            config.voice_owner = link.is_some();
        }
        let mut gateway = Self::with_services(config, services);
        gateway.2 = store;
        #[cfg(feature = "browser-turns")]
        if let Some(link) = link {
            let _ = link.set(Rc::downgrade(&gateway.0));
        }
        Ok(gateway)
    }

    /// Finish recovery before serving this Service Worker generation.
    #[cfg(feature = "browser-turns")]
    pub async fn restore_turns(&self) -> Result<(), JsError> {
        self.0
            .services()
            .turns
            .restore()
            .await
            .map_err(|_| JsError::new("Cannot recover browser turns."))
    }

    /// The service worker calls this on its timer while a durable store is attached.
    pub async fn automation_tick(&self) {
        let scheduler = self.1.borrow_mut().take();
        if let Some(mut scheduler) = scheduler {
            use crate::sqlite::statement;
            use serde_json::json;
            if scheduler.checkpoint().is_none()
                && let Some(store) = &self.2
                && let Ok(rows) = store
                    .sidecar(&[statement(
                        "SELECT at FROM automation_clock WHERE id=1",
                        json!([]),
                    )])
                    .await
                && let Some(at) = rows[0][0]["at"].as_i64()
            {
                use crate::ports::BrowserClock;
                use vis_core::ports::Clock;
                let now = BrowserClock.wall_ms() as i64;
                scheduler = vis_core::automation::Scheduler::from_checkpoint(
                    at.clamp(now - 86_400_000, now),
                );
            }
            if let Ok(report) = scheduler.pass(&self.0).await
                && report.keep_awake
                && let Some(store) = &self.2
                && let Some(at) = scheduler.checkpoint()
            {
                let _ = store
                    .sidecar(&[statement(
                        "INSERT INTO automation_clock VALUES(1,?1)
                    ON CONFLICT(id) DO UPDATE SET at=max(at,excluded.at)",
                        json!([at]),
                    )])
                    .await;
            }
            self.1.replace(Some(scheduler));
        }
    }

    /// Use the escaped target (path and raw query). Headers are flat name/value pairs.
    /// A body callback runs only when the core reads the body. It resolves to
    /// Uint8Array, or to undefined if the body exceeds `body_limit()`.
    pub async fn handle(
        &self,
        method: String,
        target: String,
        headers: Vec<String>,
        #[wasm_bindgen(
            unchecked_param_type = "(() => Promise<Uint8Array | undefined>) | undefined"
        )]
        body: Option<Function>,
        chunked: Option<bool>,
    ) -> Result<BrowserReply, JsError> {
        let mut request = Request::new(method, &target);
        let (pairs, remainder) = headers.as_chunks::<2>();
        if !remainder.is_empty() {
            return Err(JsError::new("Headers must be name/value pairs."));
        }
        for [name, value] in pairs {
            request.headers.insert(name, value.as_str());
        }
        let _ = chunked;
        if let Some(read) = body {
            #[cfg(feature = "full")]
            let streamed = chunked == Some(true)
                && request.method == "POST"
                && request.path == "/v1/decisions/models";
            #[cfg(not(feature = "full"))]
            let streamed = false;
            if streamed {
                #[cfg(feature = "full")]
                {
                    request = request.with_body_chunks(decision_chunks(read));
                }
            } else {
                request = request.with_body_reader(Box::pin(read_body(read)));
            }
        }
        // Test-only census route. A release package does not have the feature.
        #[cfg(feature = "heap-census")]
        if request.method == "GET" && request.path == "/v1/admin/heap-census" {
            return Ok(BrowserReply(Response::json(200, &crate::census::sample())));
        }
        // The browser cannot inspect PIDs. Only reap leases without a PID.
        self.0
            .release_lease_resources(self.0.reap_leases(&|_| true))
            .await;
        #[cfg(all(feature = "full", feature = "browser-turns"))]
        let live_caps = request.path == "/v1/voice/live/capabilities" && self.3.is_some();
        let response = self.0.handle(request).await;
        #[cfg(all(feature = "full", feature = "browser-turns"))]
        let response = if live_caps && response.status == 200 {
            crate::voice::advertise(response)
        } else {
            response
        };
        Ok(BrowserReply(response))
    }
}

#[cfg(all(feature = "full", feature = "browser-turns"))]
#[wasm_bindgen]
impl BrowserGateway {
    /// Bind the one-use media ticket to this page's authenticated transport.
    pub fn voice_attach(
        &self,
        session: String,
        voice: String,
        ticket: String,
        send: Function,
    ) -> bool {
        self.3.as_ref().is_some_and(|host| {
            host.attach(
                vis_core::services::VoiceTicket {
                    session,
                    voice,
                    ticket,
                    origin: None,
                },
                send,
            )
        })
    }

    pub async fn voice_input(
        &self,
        session: String,
        voice: String,
        control: String,
        bytes: Vec<u8>,
    ) {
        if let Some(host) = &self.3 {
            host.input(&self.0, &session, &voice, &control, bytes).await;
        }
    }

    pub fn voice_disconnect(&self, session: String, voice: String) {
        if let Some(host) = &self.3 {
            host.detach(&session, &voice);
        }
    }
}

impl BrowserGateway {
    /// A Rust host can join its provider and runtime ports before exposing HTTP.
    pub fn with_services(config: BrowserConfig, mut services: Services) -> Self {
        if let Some(loader) = config.openapi {
            services.openapi = Some(Rc::new(BrowserOpenApi(loader)));
        }
        #[cfg(all(feature = "full", feature = "browser-turns"))]
        let mut media = None;
        #[cfg(feature = "full")]
        if let Some(call) = config.inference {
            let models = crate::inference::BrowserInference(call);
            #[cfg(all(feature = "full", feature = "browser-turns"))]
            if config.voice_owner {
                let host = Rc::new(crate::voice::BrowserVoice::new(models.clone()));
                services.voice_media = Some(host.clone());
                media = Some(host);
            }
            let models = Rc::new(models);
            services.decision_registry = Some(models.clone());
            services.inference = Some(models);
        }
        let gateway = Gateway::with_services(
            config.core,
            Ports {
                clock: Rc::new(BrowserClock),
                random: Rc::new(BrowserRandom),
                spawner: Rc::new(BrowserSpawner),
            },
            Readiness::Ready,
            services,
        );
        #[cfg(feature = "browser-turns")]
        let gateway = Rc::new(gateway);
        Self(
            gateway,
            std::cell::RefCell::new(Some(vis_core::automation::Scheduler::default())),
            None,
            #[cfg(all(feature = "full", feature = "browser-turns"))]
            media,
        )
    }
}

#[wasm_bindgen]
pub fn body_limit() -> u32 {
    BODY_LIMIT
}

#[cfg(feature = "full")]
fn decision_chunks(
    read: Function,
) -> impl FnMut(&mut std::task::Context<'_>) -> std::task::Poll<Option<Result<Vec<u8>, ApiError>>> + Unpin
{
    use futures_util::{Stream, stream::try_unfold};
    let mut stream = Box::pin(try_unfold(read, |read| async move {
        let incomplete = |_| {
            ApiError::new(400, "invalid-request", "The request body is not complete.").closing()
        };
        let value = read.call0(&JsValue::UNDEFINED).map_err(incomplete)?;
        let value = JsFuture::from(Promise::resolve(&value))
            .await
            .map_err(incomplete)?;
        if value.is_null() {
            return Ok(None);
        }
        let too_large = || {
            let msg = "Decision archive exceeds the upload limit";
            ApiError::new(413, "upload-too-large", msg)
                .public(msg)
                .closing()
        };
        if value.is_undefined() {
            return Err(too_large());
        }
        let bytes = value.dyn_into::<Uint8Array>().map_err(incomplete)?;
        if bytes.length() > 1024 * 1024 {
            return Err(too_large());
        }
        Ok(Some((bytes.to_vec(), read)))
    }));
    move |cx| stream.as_mut().poll_next(cx)
}

async fn read_body(read: Function) -> Result<Vec<u8>, ApiError> {
    let incomplete =
        |_| ApiError::new(400, "invalid-request", "The request body is not complete.").closing();
    let value = read.call0(&JsValue::UNDEFINED).map_err(incomplete)?;
    let value = JsFuture::from(Promise::resolve(&value))
        .await
        .map_err(incomplete)?;
    let too_large = || {
        ApiError::new(
            413,
            "payload-too-large",
            "The request body exceeds the browser limit.",
        )
        .closing()
    };
    if value.is_undefined() {
        return Err(too_large());
    }
    let bytes = value.dyn_into::<Uint8Array>().map_err(incomplete)?;
    if bytes.length() > BODY_LIMIT {
        return Err(too_large());
    }
    Ok(bytes.to_vec())
}

#[derive(Debug)]
#[wasm_bindgen]
pub struct BrowserReply(Response);

#[wasm_bindgen]
impl BrowserReply {
    #[wasm_bindgen(getter)]
    pub fn status(&self) -> u16 {
        self.0.status
    }

    /// Returns flat name/value pairs.
    pub fn headers(&self) -> Vec<String> {
        self.0
            .headers
            .iter()
            .flat_map(|(k, v)| [k.into(), v.into()])
            .collect()
    }

    pub fn take_bytes(&mut self) -> Option<Vec<u8>> {
        if matches!(self.0.body, Body::Bytes(_))
            && let Body::Bytes(bytes) = std::mem::replace(&mut self.0.body, Body::Empty)
        {
            return Some(bytes);
        }
        None
    }

    pub fn take_stream(&mut self) -> Option<BrowserStream> {
        if matches!(self.0.body, Body::Stream(_))
            && let Body::Stream(stream) = std::mem::replace(&mut self.0.body, Body::Empty)
        {
            return Some(BrowserStream::new(stream));
        }
        None
    }
}
