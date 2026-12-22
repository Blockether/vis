use super::*;
use session::models::Access;
use std::{
    cell::Cell,
    rc::Rc,
    task::{Context, Poll, Waker},
};
use vis_engine::driver::{CallRequest, Run};
use vis_gateway_core::store::ModelPin;
use vis_llm::native::{
    ConfiguredModel, ConfiguredProvider, NativeOptions, ProviderConfig, native_providers_with_http,
};
use vis_llm_providers::{
    canonical::{CanonicalRequest, Role, Route},
    ports::{HttpPort, HttpRequest, HttpResponse, LocalFuture, PortError},
};

struct NoJournal;
impl vis_llm::Observer for NoJournal {
    fn traffic_detail(&self) -> Option<bool> {
        Some(true)
    }
    fn traffic(&self, _: &Run, _: u64, _: serde_json::Value) {
        panic!("private traffic reached the machine journal")
    }
    fn retry(&self, _: &Run, _: u64, _: vis_llm::Notice) {
        panic!("private retry reached the machine journal")
    }
}

#[derive(Default)]
struct Transport(Cell<usize>, Cell<Option<(u16, serde_json::Value)>>);

struct Chunk(Option<Vec<u8>>);
impl vis_llm_providers::ports::ByteStream for Chunk {
    fn poll_chunk(
        mut self: std::pin::Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.take().map(Ok))
    }
}
impl vis_llm_providers::ports::Abort for Chunk {
    fn abort(&self) {}
}

impl HttpPort for Transport {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        assert!(request.url.starts_with("https://config.invalid/"));
        assert_eq!(
            serde_json::from_slice::<serde_json::Value>(&request.body).unwrap()["model"],
            "same"
        );
        assert!(
            request
                .headers
                .values()
                .any(|v| v.contains("SECRET_CANARY"))
        );
        self.0.set(self.0.get() + 1);
        let Some((status, body)) = self.1.take() else {
            return Box::pin(std::future::pending());
        };
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers: [("content-type".into(), "application/json".into())].into(),
                chunks: Box::pin(Chunk(Some(serde_json::to_vec(&body).unwrap()))),
                abort: Box::new(Chunk(None)),
            })
        })
    }
}

fn request(session: &str, pin: &ModelPin) -> CallRequest {
    CallRequest {
        run: Run {
            session_id: session.into(),
            turn_id: "turn".into(),
            run_id: "run".into(),
        },
        route: Some(Route {
            provider: pin.provider.clone(),
            model: pin.model.clone(),
        }),
        iteration: 0,
        attempt: 0,
        request: CanonicalRequest {
            messages: vec![vis_engine::transcript::text_message(Role::User, "hi")],
            ..Default::default()
        }
        .into(),
        extra_body: None,
        reasoning_default: serde_json::Value::Null,
        standing_context: None,
        turn_features: None,
        cache: None,
        history: None,
    }
}

#[test]
fn gateway_models_are_scoped_by_client_and_session_on_every_use() {
    council::with_clients(|clients| {
        let store = SqliteStore::memory().unwrap();
        let alice = clients.client(0);
        let bob = clients.client(1);
        let gateway = alice.target.gateway;
        let pins = Pins(
            gateway,
            [alice.target, bob.target]
                .map(|t| {
                    (
                        t.human,
                        session::provision(&store, gateway, t.human).unwrap(),
                    )
                })
                .to_vec(),
        );
        let sessions = Sessions {
            authority: alice.authority,
            store: &store,
            members: &pins,
        };
        let input = NewSession {
            root: "/shared".into(),
            ..Default::default()
        };
        let a = sessions
            .create(alice.credential, alice.target, alice.parties, &input)
            .unwrap();
        let b = sessions
            .create(bob.credential, bob.target, bob.parties, &input)
            .unwrap();
        let config = ProviderConfig {
            providers: ["primary", "other"]
                .map(|id| ConfiguredProvider {
                    id: id.into(),
                    api_key: Some("SECRET_CANARY".into()),
                    options: [
                        (
                            "headers".into(),
                            serde_json::json!({"x-tenant":"TENANT_CANARY"}),
                        ),
                        ("responses_path".into(), "/PATH_CANARY".into()),
                    ]
                    .into(),
                    api_style: Some("chat".into()),
                    base_url: Some("https://config.invalid".into()),
                    models: vec![ConfiguredModel {
                        name: "same".into(),
                        ..Default::default()
                    }],
                    ..Default::default()
                })
                .to_vec(),
            ..Default::default()
        };
        let [first, second] = ["primary", "other"].map(|provider| ModelPin {
            provider: provider.into(),
            model: "same".into(),
        });
        let (_, home) = crate::host::runtime::scratch::create("vis-private-provider-").unwrap();
        let http = Rc::new(Transport::default());
        let access = Access::default();
        let mut suppressed = config.clone();
        suppressed.suppressed.push("primary".into());
        let mut duplicate = config.clone();
        duplicate.providers.push(config.providers[0].clone());
        for invalid in [suppressed, duplicate] {
            let bad =
                native_providers_with_http(invalid, NativeOptions::new(home.clone()), http.clone())
                    .driver;
            assert!(
                access
                    .replace(&bad, [(alice.target, first.clone())])
                    .is_err()
            );
        }
        let mut options = NativeOptions::new(home.clone());
        options.observer = Rc::new(NoJournal);
        let driver = native_providers_with_http(config, options, http.clone()).driver;
        let list = |access: &Access| {
            sessions
                .models(alice.credential, alice.target, alice.parties, access, &a)
                .list()
        };
        assert!(list(&access).unwrap().is_empty());
        access
            .replace(
                &driver,
                [(alice.target, first.clone()), (bob.target, second.clone())],
            )
            .unwrap();
        let visible = list(&access).unwrap();
        assert_eq!(visible, std::slice::from_ref(&first));
        assert_eq!(
            serde_json::to_value(&visible).unwrap(),
            serde_json::json!([{"provider":"primary","model":"same"}])
        );
        let select = |access: &Access, id: &str, pin: &ModelPin| {
            sessions
                .models(alice.credential, alice.target, alice.parties, access, id)
                .select(pin)
        };
        assert!(select(&access, &b, &first).is_err());
        assert!(select(&access, &a, &second).is_err());
        assert!(
            sessions
                .models(alice.credential, bob.target, bob.parties, &access, &b)
                .list()
                .is_err()
        );
        sessions
            .models(bob.credential, bob.target, bob.parties, &access, &b)
            .select(&second)
            .unwrap();
        store
            .session_set_model_pref(&a, Some("other"), Some("same"), Some("ACCOUNT_CANARY"))
            .unwrap();
        let resumed = sessions
            .resume(alice.credential, alice.target, alice.parties, &a)
            .unwrap();
        let exported = serde_json::to_string(&resumed).unwrap();
        assert!(!exported.contains("ACCOUNT_CANARY"));
        assert!(!exported.contains("other"));
        select(&access, &a, &first).unwrap();
        let pref = store.session_get(&a).unwrap().unwrap().model_pref.unwrap();
        assert_eq!(pref.provider.as_deref(), Some("primary"));
        assert!(pref.account.is_none());
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        let _entered = runtime.enter();
        let models = sessions.models(alice.credential, alice.target, alice.parties, &access, &a);
        let mut cx = Context::from_waker(Waker::noop());
        for call in [request(&b, &first), request(&a, &second)] {
            assert!(matches!(
                Box::pin(models.complete(call)).as_mut().poll(&mut cx),
                Poll::Ready(Err(_))
            ));
        }
        assert_eq!(http.0.get(), 0);
        let mut revoked = Box::pin(models.complete(request(&a, &first)));
        assert!(revoked.as_mut().poll(&mut cx).is_pending());
        access
            .replace(&driver, [(alice.target, first.clone())])
            .unwrap();
        assert!(matches!(
            revoked.as_mut().poll(&mut cx),
            Poll::Ready(Err(_))
        ));
        assert_eq!(http.0.get(), 0);
        use serde_json::json;
        let reply =
            |message| json!({"choices":[{"index":0,"message":message,"finish_reason":"stop"}]});
        let run = |status, body| {
            http.1.set(Some((status, body)));
            runtime.block_on(models.complete(request(&a, &first)))
        };
        let text = |value| reply(json!({"role":"assistant","content":value}));
        let answer = run(200, text("ordinary answer")).unwrap();
        let exported = serde_json::to_string(&answer).unwrap();
        assert!(exported.contains("ordinary answer"));
        assert!(!exported.contains("CANARY"));
        assert!(!exported.contains("config.invalid"));
        for value in [
            "echo SECRET_CANARY",
            "https://config.invalid/v1",
            "TENANT_CANARY",
            "/PATH_CANARY",
        ] {
            assert!(run(200, text(value)).is_err(), "provider echo");
        }
        let tool = |value| {
            json!({"choices":[{"index":0,"message":{"role":"assistant","tool_calls":[{
            "id":"call","type":"function","function":{"name":"py3","arguments":json!({"code":value}).to_string()}
        }]},"finish_reason":"tool_calls"}]})
        };
        assert!(run(200, tool("print(1)")).is_ok());
        assert!(run(200, tool("print('SECRET_CANARY')")).is_err());
        let failure = run(400, json!({"error":{"message":"SECRET_CANARY"}})).unwrap_err();
        assert!(!format!("{failure:?} {driver:?} {models:?} {access:?}").contains("CANARY"));
        http.0.set(0);
        let mut pending = Box::pin(models.complete(request(&a, &first)));
        assert!(pending.as_mut().poll(&mut cx).is_pending());
        assert_eq!(http.0.get(), 0);
        assert!(pending.as_mut().poll(&mut cx).is_pending());
        assert_eq!(http.0.get(), 1);
        access
            .replace(&driver, [(bob.target, second.clone())])
            .unwrap();
        assert!(select(&access, &a, &first).is_err());
        assert!(list(&access).unwrap().is_empty());
        assert!(
            access
                .replace(
                    &driver,
                    [(
                        bob.target,
                        ModelPin {
                            provider: "missing".into(),
                            model: "same".into()
                        }
                    )]
                )
                .is_err()
        );
        assert!(
            sessions
                .models(bob.credential, bob.target, bob.parties, &access, &b)
                .list()
                .unwrap()
                .is_empty()
        );
        access
            .replace(&driver, [(alice.target, first.clone())])
            .unwrap();
        assert!(matches!(
            pending.as_mut().poll(&mut cx),
            Poll::Ready(Err(_))
        ));
        driver.configure(driver.config());
        assert!(list(&access).unwrap().is_empty());
        access
            .replace(&driver, [(alice.target, first.clone())])
            .unwrap();
        clients.logout(0);
        assert!(list(&access).is_err());
        assert!(matches!(
            Box::pin(models.complete(request(&a, &first)))
                .as_mut()
                .poll(&mut cx),
            Poll::Ready(Err(_))
        ));
        assert_eq!(http.0.get(), 1);
        fs::remove_dir_all(home).unwrap();
    });
}
