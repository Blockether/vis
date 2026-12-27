//! The public OpenRouter catalog has no credentials and can survive a restart.
use super::*;
use crate::native::credentials::{read, write_at};
use serde::Serialize;
use serde_json::Map;
use std::{
    fs,
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    time::UNIX_EPOCH,
};
use tokio::sync::Mutex;
use vis_contract::{
    config::configured_rates,
    foreign::{count, fields, filled, flag, words},
    provider::{Pricing, PricingSource},
};
use vis_llm_providers::{codec::ProviderFacts, presets::CatalogSource};

pub(super) fn stock(def: &Definition) -> bool {
    def.id == "openrouter"
        && def
            .base_url
            .as_deref()
            .is_none_or(|url| url.trim_end_matches('/') == def.preset_or_custom().base_url)
}

pub(super) struct Cache {
    path: PathBuf,
    ready: AtomicBool,
    next_ms: AtomicU64,
    refresh: Arc<Mutex<()>>,
}

/// A model in the file. A null value is not written: readers expect a value or no key.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
struct Row {
    #[serde(deserialize_with = "count", skip_serializing_if = "Option::is_none")]
    context: Option<u64>,
    #[serde(deserialize_with = "count", skip_serializing_if = "Option::is_none")]
    output_limit: Option<u64>,
    /// A file from before the rename has the older key. The next save writes the new one.
    #[serde(
        alias = "is_tool_call",
        deserialize_with = "flag",
        skip_serializing_if = "Option::is_none"
    )]
    is_tools_supported: Option<bool>,
    #[serde(
        alias = "is_reasoning",
        deserialize_with = "flag",
        skip_serializing_if = "Option::is_none"
    )]
    is_reasoning_supported: Option<bool>,
    #[serde(deserialize_with = "filled", skip_serializing_if = "Option::is_none")]
    label: Option<String>,
    #[serde(
        deserialize_with = "configured_rates",
        skip_serializing_if = "Option::is_none"
    )]
    pricing: Option<Pricing>,
    #[serde(deserialize_with = "words")]
    input_modalities: Vec<String>,
    #[serde(deserialize_with = "words")]
    output_modalities: Vec<String>,
}

impl Row {
    fn of(model: &Model) -> Self {
        Self {
            context: model.context,
            output_limit: model.output_limit,
            is_tools_supported: model.tool_call,
            is_reasoning_supported: model.reasoning,
            label: model.label.clone(),
            pricing: model.pricing.clone(),
            input_modalities: model.input_modalities.iter().cloned().collect(),
            output_modalities: model.output_modalities.iter().cloned().collect(),
        }
    }

    fn model(self, name: String) -> Model {
        Model {
            name,
            label: self.label,
            context: self.context.filter(|n| *n > 0),
            output_limit: self.output_limit.filter(|n| *n > 0),
            tool_call: self.is_tools_supported,
            reasoning: self.is_reasoning_supported,
            input_modalities: self.input_modalities.into_iter().collect(),
            output_modalities: self.output_modalities.into_iter().collect(),
            pricing_source: self.pricing.as_ref().map(|_| PricingSource::Provider),
            pricing: self.pricing,
            ..Model::default()
        }
    }
}

impl Cache {
    pub(super) fn new(home: &Path) -> Self {
        Self {
            path: home.join("cache/openrouter/models.json"),
            ready: AtomicBool::new(false),
            next_ms: AtomicU64::new(0),
            refresh: Arc::default(),
        }
    }

    fn load(&self, now: i64) -> Option<(Vec<Model>, u64)> {
        let meta = fs::symlink_metadata(&self.path).ok()?;
        if !meta.is_file() {
            return None;
        }
        let time = meta.modified().ok()?.duration_since(UNIX_EPOCH).ok()?;
        let age = now
            .saturating_sub(i64::try_from(time.as_millis()).ok()?)
            .max(0) as u64;
        let file: Map<String, Value> = serde_json::from_slice(&read(&self.path).ok()??).ok()?;
        let rows = file.into_iter();
        let rows = rows.filter(|(id, row)| !id.trim().is_empty() && row.is_object());
        let rows: Vec<_> = rows
            .map(|(id, row)| foreign::view::<Row>(&row).model(id))
            .collect();
        (!rows.is_empty()).then_some((rows, catalog::OPENROUTER_FRESH_MS.saturating_sub(age)))
    }

    fn save(&self, models: &[Model]) {
        let rows: BTreeMap<_, _> = models.iter().map(|m| (&m.name, Row::of(m))).collect();
        if let Ok(bytes) = serde_json::to_vec(&rows)
            && bytes.len() <= 1 << 20
        {
            let _ = write_at(&self.path, &bytes);
        }
    }
}

impl Routes {
    pub(super) fn load_openrouter(&self) {
        let cache = &self.openrouter;
        cache.ready.store(false, Ordering::SeqCst);
        cache.next_ms.store(0, Ordering::SeqCst);
        if self.lookup("openrouter").as_ref().is_some_and(stock)
            && let Some((rows, fresh_ms)) = cache.load(self.time.wall_ms())
        {
            self.driver.live_models("openrouter", rows);
            cache.ready.store(true, Ordering::SeqCst);
            cache.next_ms.store(
                self.time.monotonic_ms().saturating_add(fresh_ms),
                Ordering::SeqCst,
            );
        }
    }

    pub(super) async fn openrouter_models(&self) {
        let cache = &self.openrouter;
        if self.time.monotonic_ms() < cache.next_ms.load(Ordering::SeqCst) {
            return;
        }
        if !cache.ready.load(Ordering::SeqCst) {
            let _guard = cache.refresh.lock().await;
            self.refresh_openrouter().await;
            return;
        }
        if let Ok(guard) = cache.refresh.clone().try_lock_owned()
            && let Some(routes) = self.weak.upgrade()
        {
            tokio::spawn(async move {
                routes.refresh_openrouter().await;
                drop(guard);
            });
        }
    }

    pub(super) async fn reread_openrouter(&self) {
        let cache = &self.openrouter;
        let _guard = cache.refresh.lock().await;
        cache.next_ms.store(0, Ordering::SeqCst);
        self.refresh_openrouter().await;
    }

    async fn refresh_openrouter(&self) {
        let cache = &self.openrouter;
        let now = self.time.monotonic_ms();
        if now < cache.next_ms.load(Ordering::SeqCst)
            || !self.lookup("openrouter").as_ref().is_some_and(stock)
        {
            return;
        }
        let Some(preset) = preset("openrouter") else {
            return;
        };
        let facts = ProviderFacts {
            base_url: preset.base_url.into(),
            ..ProviderFacts::default()
        };
        let Some(request) = catalog::model_request(*preset, &facts, None) else {
            return;
        };
        let refreshed = self
            .exchange(request, 15_000)
            .await
            .ok()
            .and_then(|(code, body)| {
                catalog::parse_models(CatalogSource::OpenRouter, code, &body).ok()
            })
            .filter(|models| !models.is_empty());
        if !self.lookup("openrouter").as_ref().is_some_and(stock) {
            return;
        }
        let keep_ms = if let Some(models) = refreshed {
            cache.save(&models);
            self.driver.live_models("openrouter", models);
            cache.ready.store(true, Ordering::SeqCst);
            catalog::OPENROUTER_FRESH_MS
        } else {
            catalog::LIVE_FRESH_MS
        };
        cache.next_ms.store(
            self.time.monotonic_ms().saturating_add(keep_ms),
            Ordering::SeqCst,
        );
    }

    pub(super) async fn openrouter_status(&self, def: &Definition) -> AuthStatus {
        let status = async {
            let resolved = self.credentials.resolve(&def.id, None).await.ok()?;
            resolved.credential.as_ref()?;
            let facts = def.facts(def.preset_or_custom().style, &resolved);
            let (request, _) = limits::usage_request(&facts, None, None)?;
            Some(match self.exchange(request, 4000).await {
                Ok((401 | 403, _)) => AuthStatus::new(AuthState::Rejected, false),
                Ok((200..=299, body)) if describes_key(&body) => {
                    AuthStatus::new(AuthState::Verified, true)
                }
                _ => AuthStatus::new(AuthState::Degraded, true),
            })
        }
        .await
        .unwrap_or_else(unknown_status);
        self.cache_status(def, status)
    }
}

/// Whether an answer about a key has the facts of the key.
fn describes_key(body: &str) -> bool {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Reply {
        #[serde(deserialize_with = "fields")]
        data: Option<Map<String, Value>>,
    }
    foreign::read::<Reply>(body).is_ok_and(|reply| reply.data.is_some())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::native::{NativeOptions, native_providers_with_http};
    use std::{
        collections::VecDeque,
        pin::Pin,
        task::{Context, Poll},
    };
    use vis_gateway_core::testing::race;
    use vis_llm_providers::{
        ports::{Abort, BoxFuture, ByteStream, HttpResponse, Method, PortError},
        presets::PRESETS,
    };
    use vis_testkit::assert_schema;

    struct Body(Option<Vec<u8>>);
    impl ByteStream for Body {
        fn poll_chunk(
            mut self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
            Poll::Ready(self.0.take().map(Ok))
        }
    }
    impl Abort for Body {
        fn abort(&self) {}
    }

    struct Script(Lock<VecDeque<(&'static str, u16, Value)>>);
    impl Script {
        fn new(replies: impl IntoIterator<Item = (&'static str, u16, Value)>) -> Arc<Self> {
            Arc::new(Self(Lock::new(replies.into_iter().collect())))
        }
    }
    impl HttpPort for Script {
        fn send(&self, req: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
            let (path, status, body) = self.0.lock().pop_front().expect("unexpected request");
            assert_eq!(req.url, format!("https://openrouter.ai/api/v1/{path}"));
            assert_eq!(req.method, Method::Get);
            if path == "models" {
                assert!(!req.headers.contains_key("authorization"));
            } else {
                assert_eq!(req.headers["authorization"], "Bearer fixture-key");
            }
            Box::pin(async move {
                // Let other readers run while this request is in flight.
                tokio::task::yield_now().await;
                Ok(HttpResponse {
                    status,
                    headers: Default::default(),
                    chunks: Box::pin(Body(Some(body.to_string().into_bytes()))),
                    abort: Box::new(Body(None)),
                })
            })
        }
    }

    fn config() -> ProviderConfig {
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: "openrouter".into(),
                api_key: Some("fixture-key".into()),
                ..ConfiguredProvider::default()
            }],
            suppressed: PRESETS
                .iter()
                .filter(|p| p.id != "openrouter")
                .map(|p| p.id.into())
                .collect(),
            ..ProviderConfig::default()
        }
    }

    #[tokio::test]
    async fn catalog_refresh_is_public_and_auth_checks_the_key() {
        let home = tempfile::tempdir().unwrap();
        let script = Arc::new(Script(Lock::new(VecDeque::from([
            (
                "models",
                200,
                json!({"data":[{
                    "id":"vendor/custom", "context_length":6144,
                    "top_provider":{"context_length":4096,"max_completion_tokens":4096},
                    "supported_parameters":["tools","reasoning"],
                    "pricing":{"prompt":"0.000002","completion":"0.000004"}
                }]}),
            ),
            ("key", 401, Value::Null),
        ]))));
        let host = native_providers_with_http(
            config(),
            NativeOptions::new(home.path().into()),
            script.clone(),
        );
        for _ in 0..2 {
            let models = host
                .routes
                .provider(
                    ProviderOp::Models,
                    Some("openrouter".into()),
                    None,
                    json!({"show_all":true}),
                )
                .await
                .unwrap();
            assert_schema("gateway", "provider_models", &models);
            assert!(
                models["models"]
                    .as_array()
                    .unwrap()
                    .contains(&json!("vendor/custom"))
            );
        }
        let status = host
            .routes
            .provider(
                ProviderOp::Status,
                Some("openrouter".into()),
                None,
                Value::Null,
            )
            .await
            .unwrap();
        assert_eq!(status["status"]["auth_state"], "rejected");
        assert!(script.0.lock().is_empty());
        // A new driver hydrates from the same disk catalog without a network request.
        let host =
            native_providers_with_http(config(), NativeOptions::new(home.path().into()), script);
        let model = host
            .driver
            .fleet()
            .remove(0)
            .models
            .into_iter()
            .find(|row| row.name == "vendor/custom")
            .unwrap();
        assert_eq!(model.context, Some(4096));
        assert_eq!(model.output_limit, Some(4096));
        assert_eq!(model.tool_call, Some(true));
        assert_eq!(model.reasoning, Some(true));
        assert_eq!(model.pricing.unwrap().input, 2.0);
    }

    #[tokio::test]
    async fn a_plain_fleet_read_reuses_a_good_check_and_a_forced_one_asks() {
        use vis_gateway_core::services::{Probe, Routing};
        let home = tempfile::tempdir().unwrap();
        let used = |n: u32| json!({"data":{"limit":10,"usage":n}});
        let models = json!({"data":[{"id":"vendor/one"}]});
        // The script panics on a request that is not in this list.
        let script = Script::new([
            ("models", 200, models),
            ("key", 200, used(1)),
            ("key", 200, used(1)),
            ("key", 401, Value::Null),
            ("key", 200, used(1)),
        ]);
        let (_, routes) = crate::native::host::native_routes(
            config(),
            NativeOptions::new(home.path().into()),
            script.clone(),
        );
        let read = async |probe| {
            let fleet = routes.snapshot(probe).await.unwrap();
            assert_schema("gateway", "router_fleet", &fleet);
            fleet["providers"][0]["status"]["auth_state"].clone()
        };
        assert_eq!(read(Probe::Recent).await, "verified");
        assert_eq!(script.0.lock().len(), 2);
        assert_eq!(read(Probe::Recent).await, "verified");
        assert_eq!(script.0.lock().len(), 2);
        assert_eq!(read(Probe::All).await, "rejected");
        // A bad check does not hold.
        assert_eq!(read(Probe::Recent).await, "verified");
        assert!(script.0.lock().is_empty());
    }

    #[tokio::test]
    async fn concurrent_limits_reads_share_one_refused_usage_call() {
        let home = tempfile::tempdir().unwrap();
        let script = Script::new([("key", 429, Value::Null)]);
        let host = native_providers_with_http(
            config(),
            NativeOptions::new(home.path().into()),
            script.clone(),
        );
        let read = || {
            host.routes.provider(
                ProviderOp::Limits,
                Some("openrouter".into()),
                None,
                Value::Null,
            )
        };
        // The script panics on a second usage request.
        let (a, b, c) = tokio::join!(read(), read(), read());
        let later = read().await.unwrap();
        for report in [a.unwrap(), b.unwrap(), c.unwrap(), later] {
            assert_schema("gateway", "provider_limits", &report);
            assert_eq!(report["report"]["status"], "error");
            assert_eq!(report["report"]["error"]["data"]["status"], 429);
        }
        assert!(script.0.lock().is_empty());
    }

    #[tokio::test]
    async fn background_and_client_share_quota_and_recovery() {
        use vis_gateway_core::services::Routing;
        let home = tempfile::tempdir().unwrap();
        let used = |n: u32| json!({"data":{"limit":10,"usage":n}});
        let script = Script::new([("key", 200, used(10)), ("key", 200, used(1))]);
        let (driver, routes) = crate::native::host::native_routes(
            config(),
            NativeOptions::new(home.path().into()),
            script.clone(),
        );
        let read = routes.provider(
            ProviderOp::Limits,
            Some("openrouter".into()),
            None,
            Value::Null,
        );
        let started = routes.time.monotonic_ms();
        let ((), report) = tokio::join!(routes.refresh_limits(), read);
        assert_eq!(report.unwrap()["report"]["status"], "ok");
        let expires = routes.usage.lock().reports["openrouter"].expires_at_ms;
        assert!((started + 180_000..=routes.time.monotonic_ms() + 180_000).contains(&expires));
        assert!(!driver.route_available("openrouter"));
        assert!(!routes.route_available("openrouter"));
        routes
            .usage
            .lock()
            .reports
            .get_mut("openrouter")
            .unwrap()
            .expires_at_ms = 0;
        routes.refresh_limits().await;
        assert!(driver.route_available("openrouter"));
        assert!(script.0.lock().is_empty());
    }

    #[tokio::test]
    async fn a_flush_during_a_usage_check_drops_its_answer() {
        let home = tempfile::tempdir().unwrap();
        let used = |n: u32| json!({"data":{"limit":10,"usage":n}});
        let script = Script::new([("key", 200, used(1)), ("key", 200, used(2))]);
        let (_, routes) = crate::native::host::native_routes(
            config(),
            NativeOptions::new(home.path().into()),
            script.clone(),
        );
        let read = || {
            routes.provider(
                ProviderOp::Limits,
                Some("openrouter".into()),
                None,
                Value::Null,
            )
        };
        let spent = |report: Value| report["report"]["dynamic"]["limits"][0]["used"].clone();
        // The flush lands while the first usage request is in flight.
        let (during, ()) = tokio::join!(read(), async { routes.forget_usage("openrouter") });
        assert_eq!(spent(during.unwrap()), 1.0);
        // The answer from before the flush is not kept: the next read asks again.
        assert_eq!(spent(read().await.unwrap()), 2.0);
        assert!(script.0.lock().is_empty());
    }

    /// Answers each request at once with a spent limit.
    struct Spent;
    impl HttpPort for Spent {
        fn send(&self, _: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
            let body = json!({"data":{"limit":1,"usage":1,"limit_remaining":0}});
            Box::pin(async move {
                Ok(HttpResponse {
                    status: 200,
                    headers: Default::default(),
                    chunks: Box::pin(Body(Some(body.to_string().into_bytes()))),
                    abort: Box::new(Body(None)),
                })
            })
        }
    }

    #[test]
    fn a_flush_leaves_no_quota_block_without_its_report() {
        let home = tempfile::tempdir().unwrap();
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_time()
            .build()
            .unwrap();
        let (driver, routes) = crate::native::host::native_routes(
            config(),
            NativeOptions::new(home.path().into()),
            Arc::new(Spent),
        );
        let def = routes.definition("openrouter");
        race(
            || {
                routes.forget_usage("openrouter");
                let entry = runtime.block_on(routes.fetch_usage(&def, None, 1_000));
                let flight = Arc::new(tokio::sync::OnceCell::new_with(Some(entry)));
                routes
                    .usage
                    .lock()
                    .fetches
                    .insert("openrouter".into(), flight);
            },
            |()| drop(runtime.block_on(routes.usage(&def, 1_000))),
            |()| routes.forget_usage("openrouter"),
            |()| {
                let is_reported = routes.report("openrouter").is_some();
                assert_eq!(driver.route_available("openrouter"), !is_reported);
            },
        );
    }

    #[test]
    fn a_flush_removes_the_models_with_their_time() {
        let home = tempfile::tempdir().unwrap();
        let (driver, routes) = crate::native::host::native_routes(
            config(),
            NativeOptions::new(home.path().into()),
            Arc::new(Spent),
        );
        let live = || vec![Model::from_name("vendor/live")];
        race(
            || routes.flush("openrouter"),
            |()| routes.keep_models("openrouter", live()),
            |()| routes.flush("openrouter"),
            |()| {
                let is_fresh = routes.catalog_at.lock().contains_key("openrouter");
                let is_listed = driver.with_rows(|rows| {
                    rows.iter()
                        .flat_map(|row| &row.models)
                        .any(|model| model.name == "vendor/live")
                });
                assert_eq!(is_fresh, is_listed);
            },
        );
    }

    #[tokio::test]
    async fn a_refused_usage_check_serves_the_last_good_report_without_asking_again() {
        let home = tempfile::tempdir().unwrap();
        let good = json!({"data":{"limit":10,"usage":1}});
        let script = Script::new([("key", 200, good), ("key", 429, Value::Null)]);
        let (_, routes) = crate::native::host::native_routes(
            config(),
            NativeOptions::new(home.path().into()),
            script.clone(),
        );
        let read = || {
            routes.provider(
                ProviderOp::Limits,
                Some("openrouter".into()),
                None,
                Value::Null,
            )
        };
        assert_eq!(read().await.unwrap()["report"]["status"], "ok");
        routes
            .usage
            .lock()
            .reports
            .get_mut("openrouter")
            .unwrap()
            .expires_at_ms = 0;
        // The script panics on a third usage request.
        let started = routes.time.monotonic_ms();
        for _ in 0..2 {
            let report = read().await.unwrap();
            assert_schema("gateway", "provider_limits", &report);
            assert_eq!(report["report"]["status"], "ok");
            assert_eq!(report["report"]["dynamic"]["limits"][0]["used"], 1.0);
            assert_eq!(
                report["report"]["dynamic"]["note"],
                "Showing the last known usage; the provider's usage endpoint returned HTTP 429, so Vis is backing off."
            );
        }
        let expires = routes.usage.lock().reports["openrouter"].expires_at_ms;
        assert!((started + 180_000..=routes.time.monotonic_ms() + 180_000).contains(&expires));
        assert!(script.0.lock().is_empty());
    }

    #[test]
    fn a_cache_with_the_older_keys_loads_and_saves_the_new_keys() {
        let home = tempfile::tempdir().unwrap();
        let cache = Cache::new(home.path());
        write_at(
            &cache.path,
            br#"{"test/old":{"is_tool_call":true,"is_reasoning":false}}"#,
        )
        .unwrap();
        let models = cache.load(0).unwrap().0;
        assert_eq!(
            (models[0].tool_call, models[0].reasoning),
            (Some(true), Some(false))
        );
        cache.save(&models);
        let saved: Value = serde_json::from_slice(&fs::read(&cache.path).unwrap()).unwrap();
        assert_eq!(
            saved["test/old"],
            json!({"is_tools_supported":true,"is_reasoning_supported":false,
                   "input_modalities":[],"output_modalities":[]})
        );
        assert_eq!(cache.load(0).unwrap().0[0].tool_call, Some(true));
    }

    #[tokio::test]
    async fn stale_stored_catalog_survives_a_failed_background_fetch() {
        let home = tempfile::tempdir().unwrap();
        let cache = Cache::new(home.path());
        write_at(
            &cache.path,
            br#"{"test/previous":{"context":1010,"output_limit":110,"is_tool_call":false}}"#,
        )
        .unwrap();
        fs::File::options()
            .write(true)
            .open(&cache.path)
            .unwrap()
            .set_modified(UNIX_EPOCH)
            .unwrap();
        let failed = Arc::new(Script(Lock::new(VecDeque::from([(
            "models",
            503,
            Value::Null,
        )]))));
        async {
            let host = native_providers_with_http(
                config(),
                NativeOptions::new(home.path().into()),
                failed.clone(),
            );
            for _ in 0..3 {
                let models = host
                    .routes
                    .provider(
                        ProviderOp::Models,
                        Some("openrouter".into()),
                        None,
                        json!({"show_all":true}),
                    )
                    .await
                    .unwrap();
                assert!(
                    models["models"]
                        .as_array()
                        .unwrap()
                        .contains(&json!("test/previous"))
                );
                tokio::task::yield_now().await;
            }
            assert!(failed.0.lock().is_empty());
            assert_eq!(cache.load(100).unwrap().0[0].tool_call, Some(false));
        }
        .await;
        let mut override_config = config();
        override_config.providers[0].base_url = Some("http://127.0.0.1:1/v1".into());
        let host = native_providers_with_http(
            override_config,
            NativeOptions::new(home.path().into()),
            failed,
        );
        assert!(
            !host.driver.fleet()[0]
                .models
                .iter()
                .any(|m| m.name == "test/previous")
        );
    }
}
